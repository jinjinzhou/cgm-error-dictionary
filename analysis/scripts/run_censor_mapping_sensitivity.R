#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

arguments <- commandArgs(trailingOnly = TRUE)
script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_time_semantics.R"))
config_path <- if (length(arguments) >= 1L) {
  normalizePath(arguments[[1]], mustWork = TRUE)
} else {
  file.path(analysis_root, "config", "analysis_config.yaml")
}
result_root <- if (length(arguments) >= 2L) {
  arguments[[2]]
} else {
  file.path(analysis_root, "results", "censor_mapping_sensitivity")
}

config <- read_analysis_config(config_path)
clinical_registry <- clinical_metric_registry(config)
validate_clinical_metric_alignment(
  clinical_registry,
  config,
  read_data_contract(config)
)
metric_registry_provenance <- clinical_metric_manifest(config)
source_path <- resolve_config_path(
  config$datasets$aireadi$parquet_path,
  config$.config_path,
  must_work = TRUE
)
source_files <- sort(list.files(
  source_path,
  pattern = "[.]parquet$",
  full.names = TRUE
))
if (!length(source_files)) {
  stop("No AI-READI Parquet files found under: ", source_path)
}
# The priority-sensitivity results: the optional third argument, or the
# configured folder (relative to the configuration file, or absolute).
time_result_root <- if (length(arguments) >= 3L) {
  normalizePath(arguments[[3]], mustWork = TRUE)
} else {
  resolve_config_path(
    config$outputs$aireadi_priority_sensitivity_dir,
    config_path,
    must_work = TRUE
  )
}
time_eligibility <- load_validated_cgm_time_eligibility(
  time_result_root,
  source_files
)

conversion_manifest_path <- file.path(source_path, "conversion_manifest.yaml")
conversion_manifest <- yaml::read_yaml(conversion_manifest_path)
run_id <- paste0(
  "aireadi-censor-sensitivity-",
  format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"),
  "-", Sys.getpid()
)
output_dir <- file.path(result_root, run_id)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

metric_parameters <- metric_registry_parameters(config)
ranges <- metric_parameters$ranges
expected_interval_minutes <- config$analysis$window$interval_minutes
primary_low <- config$analysis$glucose$primary_censor_mapping$low
primary_high <- config$analysis$glucose$primary_censor_mapping$high
sensitivity_low <- config$analysis$glucose$sensitivity_censor_mapping$low
sensitivity_high <- config$analysis$glucose$sensitivity_censor_mapping$high

policies <- data.table(
  policy_id = c(
    "map_39_401",
    "map_40_400",
    "exclude_censored"
  ),
  policy_label = c(
    "Map Low/High to 39/401 mg/dL",
    "Map Low/High to 40/400 mg/dL",
    "Exclude Low/High from numeric metrics"
  ),
  low_mapping_mg_dl = c(primary_low, sensitivity_low, NA_real_),
  high_mapping_mg_dl = c(primary_high, sensitivity_high, NA_real_),
  exclude_censored = c(FALSE, FALSE, TRUE),
  estimand_id = "reading_proportion"
)

message("Loading AI-READI value and censor fields...")
observations <- arrow::open_dataset(source_files, format = "parquet") |>
  dplyr::transmute(
    patient_id = as.character(patient_id),
    timestamp = timestamp,
    glucose_mg_dl = as.numeric(glucose_mg_dl),
    glucose_original = as.character(glucose_original),
    glucose_censor = as.character(glucose_censor)
  ) |>
  dplyr::collect()
setDT(observations)
source_row_count <- nrow(observations)
source_patient_count <- uniqueN(observations$patient_id)

observations[, glucose_censor := tolower(trimws(glucose_censor))]
observations[is.na(glucose_censor) | !nzchar(glucose_censor),
             glucose_censor := "unknown"]
allowed_censors <- c("none", "low", "high")
unexpected_censors <- setdiff(unique(observations$glucose_censor), allowed_censors)
if (length(unexpected_censors)) {
  stop(
    "Unexpected glucose_censor values: ",
    paste(unexpected_censors, collapse = ", ")
  )
}
if (anyNA(observations$patient_id) || anyNA(observations$timestamp) ||
    anyNA(observations$glucose_mg_dl) || anyNA(observations$glucose_original)) {
  stop("Required AI-READI value fields contain missing values.")
}
source_low_count <- observations[glucose_censor == "low", .N]
source_high_count <- observations[glucose_censor == "high", .N]
source_censor_summary <- observations[, .(
  records = .N,
  participants = uniqueN(patient_id)
), by = glucose_censor]
source_censor_summary[, data_stage := "source"]

# Censor-policy estimands are timestamp-dependent. Reuse the validated
# participant-intact temporal eligibility manifest so no same-timestamp row is
# selected and no timestamp is repaired in this downstream sensitivity.
observations <- observations[
  !patient_id %chin% time_eligibility$ineligible_patient_ids
]
time_eligible_row_count <- nrow(observations)
time_eligible_patient_count <- uniqueN(observations$patient_id)

observations[, semantic_value := fifelse(
  glucose_censor == "none",
  paste0("numeric:", format(glucose_mg_dl, digits = 15, scientific = FALSE)),
  paste0("censor:", glucose_censor)
)]
setorder(
  observations,
  patient_id,
  timestamp,
  semantic_value,
  glucose_original
)
observations[, timestamp_row_count := .N, by = .(patient_id, timestamp)]
observations[, timestamp_state_count := uniqueN(semantic_value),
             by = .(patient_id, timestamp)]

conflict_groups <- unique(
  observations[
    timestamp_state_count > 1L,
    .(patient_id, timestamp, timestamp_row_count, timestamp_state_count)
  ],
  by = c("patient_id", "timestamp")
)
duplicate_groups <- unique(
  observations[
    timestamp_state_count == 1L & timestamp_row_count > 1L,
    .(patient_id, timestamp, timestamp_row_count)
  ],
  by = c("patient_id", "timestamp")
)

canonical <- observations[timestamp_state_count == 1L]
canonical <- canonical[
  !duplicated(canonical, by = c("patient_id", "timestamp")),
  .(
    patient_id,
    timestamp,
    glucose_mg_dl,
    glucose_original,
    glucose_censor
  )
]
setorder(canonical, patient_id, timestamp)

time_eligible_censor_summary <- observations[, .(
  records = .N,
  participants = uniqueN(patient_id)
), by = glucose_censor]
time_eligible_censor_summary[, data_stage := "time_eligible"]
canonical_censor_summary <- canonical[, .(
  records = .N,
  participants = uniqueN(patient_id)
), by = glucose_censor]
canonical_censor_summary[, data_stage := "canonical"]
cohort_censor_summary <- rbindlist(
  list(
    source_censor_summary,
    time_eligible_censor_summary,
    canonical_censor_summary
  ),
  use.names = TRUE,
  fill = TRUE
)
cohort_censor_summary[, total_records := fcase(
  data_stage == "source", source_row_count,
  data_stage == "time_eligible", time_eligible_row_count,
  default = nrow(canonical)
)]
cohort_censor_summary[, record_pct := 100 * records / total_records]
setcolorder(
  cohort_censor_summary,
  c(
    "data_stage", "glucose_censor", "records", "record_pct",
    "participants", "total_records"
  )
)

patient_censor_profile <- canonical[, .(
  n_records = .N,
  n_low = sum(glucose_censor == "low"),
  n_high = sum(glucose_censor == "high")
), by = patient_id]
patient_censor_profile[, n_censored := n_low + n_high]
patient_censor_profile[, `:=`(
  low_pct = 100 * n_low / n_records,
  high_pct = 100 * n_high / n_records,
  censored_pct = 100 * n_censored / n_records,
  has_low = n_low > 0,
  has_high = n_high > 0,
  has_any_censor = n_censored > 0
)]
patient_censor_profile[, censor_pattern := fcase(
  n_low > 0 & n_high > 0, "both",
  n_low > 0, "low_only",
  n_high > 0, "high_only",
  default = "none"
)]
patient_censor_profile[, censor_burden_stratum := fcase(
  censored_pct == 0, "none",
  censored_pct <= 1, ">0% to 1%",
  censored_pct <= 5, ">1% to 5%",
  default = ">5%"
)]

safe_quantile <- function(values, probability) {
  values <- values[is.finite(values)]
  if (!length(values)) return(NA_real_)
  as.numeric(quantile(values, probability, names = FALSE, type = 7))
}

concentration_rows <- lapply(c("low", "high", "censored"), function(state) {
  count_field <- paste0("n_", state)
  pct_field <- paste0(state, "_pct")
  count_values <- patient_censor_profile[[count_field]]
  pct_values <- patient_censor_profile[[pct_field]]
  affected <- count_values > 0
  data.table(
    censor_state = fifelse(state == "censored", "any", state),
    cohort_participants = nrow(patient_censor_profile),
    affected_participants = sum(affected),
    affected_participant_pct = 100 * mean(affected),
    affected_records = sum(count_values),
    median_records_among_affected = if (any(affected)) {
      median(count_values[affected])
    } else NA_real_,
    p95_records_among_affected = safe_quantile(count_values[affected], 0.95),
    maximum_records_per_participant = max(count_values),
    median_participant_pct_among_affected = if (any(affected)) {
      median(pct_values[affected])
    } else NA_real_,
    p95_participant_pct_among_affected = safe_quantile(pct_values[affected], 0.95),
    maximum_participant_pct = max(pct_values)
  )
})
censor_concentration_summary <- rbindlist(concentration_rows)

metric_names <- c(
  "mean_glucose", "sd_glucose", "cv_pct", "gmi",
  "tir_70_180_pct", "titr_70_140_pct",
  "tbr_70_pct", "tbr_54_pct",
  "tar_180_pct", "tar_250_pct"
)

compute_metrics <- function(glucose) {
  glucose <- glucose[is.finite(glucose)]
  if (!length(glucose)) {
    result <- rep(NA_real_, length(metric_names))
    names(result) <- metric_names
    return(result)
  }
  mean_glucose <- mean(glucose)
  sd_glucose <- if (length(glucose) >= 2L) stats::sd(glucose) else NA_real_
  c(
    mean_glucose = mean_glucose,
    sd_glucose = sd_glucose,
    cv_pct = if (mean_glucose > 0) {
      100 * sd_glucose / mean_glucose
    } else NA_real_,
    gmi = metric_parameters$gmi_intercept +
      metric_parameters$gmi_slope * mean_glucose,
    tir_70_180_pct = 100 * mean(
      glucose >= ranges$target_lower_inclusive &
        glucose <= ranges$target_upper_inclusive
    ),
    titr_70_140_pct = 100 * mean(
      glucose >= ranges$tight_lower_inclusive &
        glucose <= ranges$tight_upper_inclusive
    ),
    tbr_70_pct = 100 * mean(glucose < ranges$low_upper_exclusive),
    tbr_54_pct = 100 * mean(glucose < ranges$very_low_upper_exclusive),
    tar_180_pct = 100 * mean(glucose > ranges$high_lower_exclusive),
    tar_250_pct = 100 * mean(glucose > ranges$very_high_lower_exclusive)
  )
}

patient_ids <- unique(canonical[, .(patient_id)])
patient_counts <- canonical[, .(
  n_original_records = .N,
  n_low = sum(glucose_censor == "low"),
  n_high = sum(glucose_censor == "high"),
  n_censored = sum(glucose_censor != "none")
), by = patient_id]

compute_policy_metrics <- function(policy) {
  working <- copy(canonical)
  if (isTRUE(policy$exclude_censored)) {
    working[glucose_censor != "none", glucose_policy := NA_real_]
    working[glucose_censor == "none", glucose_policy := glucose_mg_dl]
  } else {
    working[, glucose_policy := fcase(
      glucose_censor == "low", policy$low_mapping_mg_dl,
      glucose_censor == "high", policy$high_mapping_mg_dl,
      default = glucose_mg_dl
    )]
  }
  metrics <- working[is.finite(glucose_policy), {
    metric_values <- compute_metrics(glucose_policy)
    as.list(c(
      n_contributing_values = .N,
      represented_minutes = .N * expected_interval_minutes,
      metric_values
    ))
  }, by = patient_id]
  metrics <- merge(patient_ids, metrics, by = "patient_id", all.x = TRUE)
  metrics <- merge(metrics, patient_counts, by = "patient_id", all.x = TRUE)
  metrics[is.na(n_contributing_values), `:=`(
    n_contributing_values = 0,
    represented_minutes = 0
  )]
  metrics[, `:=`(
    policy_id = policy$policy_id,
    policy_label = policy$policy_label,
    estimand_id = policy$estimand_id,
    low_mapping_mg_dl = policy$low_mapping_mg_dl,
    high_mapping_mg_dl = policy$high_mapping_mg_dl,
    exclude_censored = policy$exclude_censored
  )]
  metrics
}

message("Computing patient metrics for three censor policies...")
metrics_by_policy <- rbindlist(lapply(seq_len(nrow(policies)), function(i) {
  compute_policy_metrics(policies[i])
}), use.names = TRUE, fill = TRUE)
metrics_by_policy[, `:=`(
  metric_configuration_version = metric_registry_provenance$version,
  clinical_population_profile_id =
    metric_registry_provenance$primary_population_profile_id
)]
setorder(metrics_by_policy, patient_id, policy_id)

primary <- metrics_by_policy[policy_id == "map_39_401"]
comparison_metrics <- metrics_by_policy[policy_id != "map_39_401"]
wide_comparison <- merge(
  comparison_metrics,
  primary,
  by = "patient_id",
  suffixes = c("_comparison", "_primary")
)

metric_differences <- rbindlist(lapply(metric_names, function(metric) {
  comparison_value <- wide_comparison[[paste0(metric, "_comparison")]]
  primary_value <- wide_comparison[[paste0(metric, "_primary")]]
  data.table(
    patient_id = wide_comparison$patient_id,
    policy_id = wide_comparison$policy_id_comparison,
    policy_label = wide_comparison$policy_label_comparison,
    metric = metric,
    primary_value = primary_value,
    comparison_value = comparison_value,
    delta = comparison_value - primary_value,
    absolute_delta = abs(comparison_value - primary_value),
    n_contributing_values_primary = wide_comparison$n_contributing_values_primary,
    n_contributing_values_comparison = wide_comparison$n_contributing_values_comparison,
    n_censored = wide_comparison$n_censored_primary
  )
}))

metric_difference_summary <- metric_differences[, {
  valid <- is.finite(delta)
  .(
    cohort_participants = uniqueN(patient_id),
    comparable_participants = sum(valid),
    participants_without_comparison = sum(!valid),
    median_delta = if (any(valid)) median(delta[valid]) else NA_real_,
    median_absolute_delta = if (any(valid)) median(absolute_delta[valid]) else NA_real_,
    p95_absolute_delta = safe_quantile(absolute_delta[valid], 0.95),
    maximum_absolute_delta = if (any(valid)) max(absolute_delta[valid]) else NA_real_,
    exactly_equal_participants = sum(valid & absolute_delta <= 1e-12)
  )
}, by = .(policy_id, policy_label, metric)]

meaningful_definitions <- data.table(
  outcome = c(
    "Mean glucose difference >=5 mg/dL",
    "Mean glucose difference >=10 mg/dL",
    "GMI difference >=0.3 percentage points",
    "TIR difference >=1 percentage point",
    "TIR difference >=5 percentage points",
    "TBR <70 difference >=0.5 percentage points",
    "TBR <70 difference >=1 percentage point",
    "TBR <54 difference >=0.25 percentage points",
    "TBR <54 difference >=0.5 percentage points"
  ),
  metric = c(
    "mean_glucose", "mean_glucose", "gmi",
    "tir_70_180_pct", "tir_70_180_pct",
    "tbr_70_pct", "tbr_70_pct", "tbr_54_pct", "tbr_54_pct"
  ),
  threshold = c(
    config$clinical_impact$mean_glucose_absolute_change_mg_dl[[1]],
    config$clinical_impact$mean_glucose_absolute_change_mg_dl[[2]],
    config$clinical_impact$gmi_absolute_change[[1]],
    config$clinical_impact$tir_absolute_change_pp[[1]],
    config$clinical_impact$tir_absolute_change_pp[[2]],
    config$clinical_impact$tbr70_absolute_change_pp[[1]],
    config$clinical_impact$tbr70_absolute_change_pp[[2]],
    config$clinical_impact$tbr54_absolute_change_pp[[1]],
    config$clinical_impact$tbr54_absolute_change_pp[[2]]
  )
)

wilson_interval <- function(successes, total, confidence_level = 0.95) {
  if (total <= 0) return(c(lower = NA_real_, upper = NA_real_))
  z <- qnorm(1 - (1 - confidence_level) / 2)
  proportion <- successes / total
  denominator <- 1 + z^2 / total
  center <- (proportion + z^2 / (2 * total)) / denominator
  half <- z * sqrt(
    (proportion * (1 - proportion) + z^2 / (4 * total)) / total
  ) / denominator
  c(lower = max(0, center - half), upper = min(1, center + half))
}

meaningful_change_summary <- rbindlist(lapply(
  seq_len(nrow(meaningful_definitions)),
  function(i) {
    definition <- meaningful_definitions[i]
    data <- metric_differences[metric == definition$metric]
    data[, {
      valid <- is.finite(absolute_delta)
      count <- sum(valid & absolute_delta >= definition$threshold)
      total <- sum(valid)
      interval <- wilson_interval(count, total)
      .(
        outcome = definition$outcome,
        metric = definition$metric,
        threshold = definition$threshold,
        count = count,
        comparable_participants = total,
        cohort_participants = uniqueN(patient_id),
        participant_pct = if (total > 0) 100 * count / total else NA_real_,
        ci_lower_pct = 100 * interval[["lower"]],
        ci_upper_pct = 100 * interval[["upper"]]
      )
    }, by = .(policy_id, policy_label)]
  }
))

analysis_target_ids <- unlist(
  config$clinical_impact$threshold_crossing_target_ids,
  use.names = FALSE
)
target_definitions <- rbindlist(lapply(
  analysis_target_ids,
  function(target_id) {
    definition <- clinical_target_definition(clinical_registry, target_id)
    data.table(
      target_id = target_id,
      target = paste(
        definition$metric_id,
        definition$comparator,
        definition$threshold
      ),
      metric = definition$metric_id,
      threshold = as.numeric(definition$threshold),
      comparator = definition$comparator,
      population_profile_id = definition$population_profile_id,
      lower_is_better = definition$comparator %in% c("lt", "le")
    )
  }
))

patient_target_crossings <- rbindlist(lapply(
  seq_len(nrow(target_definitions)),
  function(i) {
    definition <- target_definitions[i]
    primary_value <- wide_comparison[[paste0(
      definition$metric,
      "_primary"
    )]]
    comparison_value <- wide_comparison[[paste0(
      definition$metric,
      "_comparison"
    )]]
    data.table(
      patient_id = wide_comparison$patient_id,
      policy_id = wide_comparison$policy_id_comparison,
      policy_label = wide_comparison$policy_label_comparison,
      target = definition$target,
      target_id = definition$target_id,
      metric = definition$metric,
      threshold = definition$threshold,
      comparator = definition$comparator,
      population_profile_id = definition$population_profile_id,
      primary_value = primary_value,
      comparison_value = comparison_value,
      crossing = crossing_status_for_target(
        primary_value,
        comparison_value,
        as.list(definition)
      )
    )
  }
))

clinical_target_crossings <- patient_target_crossings[, {
  valid <- !is.na(crossing)
  counts <- table(factor(
    crossing[valid],
    levels = c("improved", "worsened", "none")
  ))
  .(
    comparable_participants = sum(valid),
    improved = as.integer(counts[["improved"]]),
    worsened = as.integer(counts[["worsened"]]),
    no_crossing = as.integer(counts[["none"]]),
    any_crossing = as.integer(counts[["improved"]] + counts[["worsened"]]),
    any_crossing_pct = if (sum(valid) > 0) {
      100 * (counts[["improved"]] + counts[["worsened"]]) / sum(valid)
    } else NA_real_
  )
}, by = .(
  policy_id,
  policy_label,
  target,
  target_id,
  metric,
  threshold,
  comparator,
  population_profile_id
)]

patient_any_crossing <- patient_target_crossings[, {
  valid <- !is.na(crossing)
  observed <- crossing[valid]
  .(
    comparable_targets = sum(valid),
    any_crossing = any(observed != "none"),
    crossing_direction = if (!length(observed) || all(observed == "none")) {
      "none"
    } else if (all(observed[observed != "none"] == "improved")) {
      "improved"
    } else if (all(observed[observed != "none"] == "worsened")) {
      "worsened"
    } else {
      "mixed"
    }
  )
}, by = .(patient_id, policy_id, policy_label)]

any_clinical_target_crossing <- patient_any_crossing[, {
  comparable <- comparable_targets == nrow(target_definitions)
  count <- sum(comparable & any_crossing)
  total <- sum(comparable)
  interval <- wilson_interval(count, total)
  .(
    comparable_participants = total,
    participants_without_complete_targets = .N - total,
    any_crossing_count = count,
    any_crossing_pct = if (total > 0) 100 * count / total else NA_real_,
    ci_lower_pct = 100 * interval[["lower"]],
    ci_upper_pct = 100 * interval[["upper"]],
    improved_only = sum(comparable & crossing_direction == "improved"),
    worsened_only = sum(comparable & crossing_direction == "worsened"),
    mixed_direction = sum(comparable & crossing_direction == "mixed")
  )
}, by = .(policy_id, policy_label)]

patient_absolute_differences <- dcast(
  metric_differences,
  patient_id + policy_id + policy_label ~ metric,
  value.var = "absolute_delta"
)
patient_consequences <- merge(
  patient_absolute_differences,
  patient_any_crossing[, .(
    patient_id,
    policy_id,
    comparable_targets,
    any_target_crossing = any_crossing,
    crossing_direction
  )],
  by = c("patient_id", "policy_id"),
  all.x = TRUE
)
patient_consequences <- merge(
  patient_consequences,
  patient_censor_profile[, .(
    patient_id,
    n_censored,
    censored_pct,
    censor_pattern,
    censor_burden_stratum
  )],
  by = "patient_id",
  all.x = TRUE
)
clinical_consequence_by_censor_burden <- patient_consequences[, .(
  participants = .N,
  participants_with_complete_metrics = sum(is.finite(mean_glucose)),
  participants_with_complete_targets = sum(
    comparable_targets == nrow(target_definitions)
  ),
  mean_glucose_ge_5_count = sum(mean_glucose >= 5, na.rm = TRUE),
  gmi_ge_0_3_count = sum(gmi >= 0.3, na.rm = TRUE),
  tir_ge_1pp_count = sum(tir_70_180_pct >= 1, na.rm = TRUE),
  tbr70_ge_0_5pp_count = sum(tbr_70_pct >= 0.5, na.rm = TRUE),
  tbr54_ge_0_25pp_count = sum(tbr_54_pct >= 0.25, na.rm = TRUE),
  any_target_crossing_count = sum(
    comparable_targets == nrow(target_definitions) & any_target_crossing,
    na.rm = TRUE
  ),
  any_target_crossing_pct = 100 * sum(
    comparable_targets == nrow(target_definitions) & any_target_crossing,
    na.rm = TRUE
  ) / sum(comparable_targets == nrow(target_definitions)),
  median_absolute_mean_glucose_difference = median(
    mean_glucose,
    na.rm = TRUE
  ),
  median_absolute_tir_difference_pp = median(
    tir_70_180_pct,
    na.rm = TRUE
  ),
  median_absolute_tbr54_difference_pp = median(
    tbr_54_pct,
    na.rm = TRUE
  )
), by = .(
  policy_id,
  policy_label,
  censor_pattern,
  censor_burden_stratum
)]

chart_outcomes <- c(
  "Mean glucose difference >=5 mg/dL",
  "GMI difference >=0.3 percentage points",
  "TIR difference >=1 percentage point",
  "TBR <70 difference >=0.5 percentage points",
  "TBR <54 difference >=0.25 percentage points"
)
comparison_chart_data <- meaningful_change_summary[outcome %in% chart_outcomes,
  .(
    policy_id,
    policy_label,
    outcome,
    count,
    comparable_participants,
    participant_pct,
    comparison_type = "prespecified_difference"
  )
]
comparison_chart_data <- rbind(
  comparison_chart_data,
  any_clinical_target_crossing[, .(
    policy_id,
    policy_label,
    outcome = "Any consensus target crossing",
    count = any_crossing_count,
    comparable_participants,
    participant_pct = any_crossing_pct,
    comparison_type = "consensus_target_crossing"
  )],
  use.names = TRUE
)

validation_checks <- list(
  source_row_count_matches_manifest = identical(
    as.numeric(source_row_count),
    as.numeric(conversion_manifest$record_count)
  ),
  source_patient_count_matches_manifest = identical(
    as.numeric(source_patient_count),
    as.numeric(conversion_manifest$source_file_count)
  ),
  source_low_count_matches_manifest = identical(
    as.numeric(source_low_count),
    as.numeric(conversion_manifest$low_censored_record_count)
  ),
  source_high_count_matches_manifest = identical(
    as.numeric(source_high_count),
    as.numeric(conversion_manifest$high_censored_record_count)
  ),
  time_eligible_row_count_reconciles = identical(
    as.numeric(time_eligible_row_count),
    as.numeric(time_eligibility$aggregate_summary$time_eligible_records)
  ),
  time_eligible_patient_count_reconciles = identical(
    as.numeric(time_eligible_patient_count),
    as.numeric(time_eligibility$aggregate_summary$time_eligible_participants)
  ),
  time_ineligible_participants_excluded_intact = !any(
    canonical$patient_id %chin% time_eligibility$ineligible_patient_ids
  ),
  input_rows_reconcile = identical(
    as.numeric(time_eligible_row_count),
    as.numeric(
      nrow(canonical) +
        sum(duplicate_groups$timestamp_row_count - 1L) +
        sum(conflict_groups$timestamp_row_count)
    )
  ),
  canonical_patient_timestamps_unique = !anyDuplicated(
    canonical[, .(patient_id, timestamp)]
  ),
  all_patients_all_policies = nrow(metrics_by_policy) ==
    time_eligible_patient_count * nrow(policies),
  patient_censor_strata_complete = sum(
    patient_censor_profile[, .N, by = censor_burden_stratum]$N
  ) == time_eligible_patient_count,
  primary_censor_values_match_mapping = all(
    canonical[glucose_censor == "low", glucose_mg_dl == primary_low]
  ) && all(
    canonical[glucose_censor == "high", glucose_mg_dl == primary_high]
  ),
  exclusion_counts_reconcile = all(
    metrics_by_policy[policy_id == "exclude_censored",
      n_contributing_values == n_original_records - n_censored
    ]
  ),
  mapped_range_metrics_identical = all(
    metric_differences[
      policy_id == "map_40_400" & metric %in% c(
        "tir_70_180_pct", "titr_70_140_pct", "tbr_70_pct",
        "tbr_54_pct", "tar_180_pct", "tar_250_pct"
      ),
      absolute_delta <= 1e-12
    ],
    na.rm = TRUE
  ),
  finite_metrics_for_contributing_patients = all(
    is.finite(as.matrix(metrics_by_policy[
      n_contributing_values > 0,
      ..metric_names
    ]))
  ),
  range_partition_exact = all(abs(
    metrics_by_policy[n_contributing_values > 0,
      tbr_70_pct + tir_70_180_pct + tar_180_pct
    ] - 100
  ) <= 1e-8),
  nested_ranges_valid = all(
    metrics_by_policy[n_contributing_values > 0,
      tbr_54_pct <= tbr_70_pct + 1e-10 &
        tar_250_pct <= tar_180_pct + 1e-10 &
        titr_70_140_pct <= tir_70_180_pct + 1e-10
    ]
  ),
  target_crossing_rows_complete = nrow(patient_target_crossings) ==
    time_eligible_patient_count * (nrow(policies) - 1L) *
      nrow(target_definitions)
)
if (!all(unlist(validation_checks))) {
  failed <- names(validation_checks)[!unlist(validation_checks)]
  stop("Validation failed: ", paste(failed, collapse = ", "))
}

write_parquet(
  patient_censor_profile,
  file.path(output_dir, "patient_censor_profile.parquet"),
  compression = config$outputs$compression
)
write_parquet(
  metrics_by_policy,
  file.path(output_dir, "patient_metrics_by_censor_policy.parquet"),
  compression = config$outputs$compression
)
write_parquet(
  metric_differences,
  file.path(output_dir, "patient_metric_differences.parquet"),
  compression = config$outputs$compression
)
write_parquet(
  patient_target_crossings,
  file.path(output_dir, "patient_target_crossings.parquet"),
  compression = config$outputs$compression
)
write_parquet(
  patient_any_crossing,
  file.path(output_dir, "patient_any_target_crossing.parquet"),
  compression = config$outputs$compression
)
fwrite(cohort_censor_summary,
       file.path(output_dir, "cohort_censor_summary.csv"))
fwrite(censor_concentration_summary,
       file.path(output_dir, "censor_concentration_summary.csv"))
fwrite(metric_difference_summary,
       file.path(output_dir, "metric_difference_summary.csv"))
fwrite(meaningful_change_summary,
       file.path(output_dir, "meaningful_change_summary.csv"))
fwrite(clinical_target_crossings,
       file.path(output_dir, "clinical_target_crossings.csv"))
fwrite(any_clinical_target_crossing,
       file.path(output_dir, "any_clinical_target_crossing.csv"))
fwrite(clinical_consequence_by_censor_burden,
       file.path(output_dir, "clinical_consequence_by_censor_burden.csv"))
fwrite(comparison_chart_data,
       file.path(output_dir, "comparison_chart_data.csv"))
fwrite(
  as.data.table(time_eligibility$aggregate_summary),
  file.path(output_dir, "time_eligibility_summary.csv")
)

validation_summary <- list(
  run_id = run_id,
  status = "passed",
  checks = validation_checks,
  source_rows = source_row_count,
  source_participants = source_patient_count,
  time_eligible_rows = time_eligible_row_count,
  time_eligible_participants = time_eligible_patient_count,
  canonical_rows = nrow(canonical),
  canonical_participants = uniqueN(canonical$patient_id),
  exact_duplicate_groups = nrow(duplicate_groups),
  exact_duplicate_excess_rows = sum(
    duplicate_groups$timestamp_row_count - 1L
  ),
  conflicting_timestamp_groups = nrow(conflict_groups),
  conflicting_rows_quarantined = sum(conflict_groups$timestamp_row_count),
  policies = as.list(policies$policy_id),
  metrics = as.list(metric_names)
)
yaml::write_yaml(
  validation_summary,
  file.path(output_dir, "validation_summary.yaml")
)

script_md5 <- unname(tools::md5sum(normalizePath(script_path, mustWork = TRUE)))
manifest <- list(
  run_id = run_id,
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  purpose = "Patient-level AI-READI sensitivity to censored Low/High handling",
  source_release = config$datasets$aireadi$release,
  source_path = source_path,
  source_file_count = length(source_files),
  source_row_count = source_row_count,
  source_patient_count = source_patient_count,
  time_provenance = list(
    run_id = time_eligibility$run_id,
    run_manifest_md5 = time_eligibility$manifest_md5,
    time_ineligible_participant_count =
      time_eligibility$aggregate_summary$time_ineligible_participants,
    time_ineligible_record_count =
      time_eligibility$aggregate_summary$time_ineligible_records,
    time_eligible_row_count = time_eligible_row_count,
    time_eligible_patient_count = time_eligible_patient_count,
    exclusion_policy = "exclude affected participants intact",
    timestamp_repair_applied = FALSE
  ),
  common_input = list(
    semantic_exact_duplicates = paste(
      "No same-timestamp group remained after participant-intact temporal",
      "screening; any future group is reported before canonicalization."
    ),
    unresolved_same_timestamp_states = paste(
      "Exclude the affected participant intact through the validated time",
      "eligibility manifest; do not select a tied record."
    ),
    canonical_row_count = nrow(canonical),
    canonical_patient_count = uniqueN(canonical$patient_id)
  ),
  policy_definitions = lapply(seq_len(nrow(policies)), function(i) {
    as.list(policies[i])
  }),
  primary_policy = "map_39_401",
  clinical_boundaries = config$analysis$ranges,
  target_crossings = config$clinical_impact$threshold_crossings,
  clinical_metric_registry = metric_registry_provenance,
  interpretation_limits = list(
    "Values 39 and 401 are numeric representations of censored source states, not exact sensor measurements.",
    "Mapping 40/400 tests threshold substitution; exclusion tests complete-case sensitivity and is not assumed to recover truth.",
    "All policies use reading proportions; exclusion creates gaps and may introduce informative missingness.",
    "Results characterize AI-READI Dexcom G6 and do not establish a universal device rule."
  ),
  checksums = list(
    analysis_config_md5 = unname(tools::md5sum(config_path)),
    checklist_md5 = unname(tools::md5sum(resolve_config_path(
      config$project$checklist_path, config_path
    ))),
    data_contract_md5 = unname(tools::md5sum(resolve_config_path(
      config$project$data_contract_path, config_path
    ))),
    clinical_metric_registry_md5 = metric_registry_provenance$md5,
    conversion_manifest_md5 = unname(tools::md5sum(conversion_manifest_path)),
    script_md5 = script_md5
  ),
  outputs = sort(list.files(output_dir)),
  r_version = R.version.string,
  package_versions = list(
    arrow = as.character(packageVersion("arrow")),
    data_table = as.character(packageVersion("data.table")),
    yaml = as.character(packageVersion("yaml"))
  )
)
yaml::write_yaml(manifest, file.path(output_dir, "run_manifest.yaml"))
yaml::write_yaml(
  list(run_id = run_id, output_directory = normalizePath(output_dir)),
  file.path(result_root, "latest_run.yaml")
)

message("Validated censor-mapping sensitivity run written to: ", output_dir)
