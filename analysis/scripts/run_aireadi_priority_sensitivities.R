#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(dplyr)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "cgm_patient_sensitivity.R"))
source(file.path(analysis_root, "R", "cgm_selective_missingness.R"))
source(file.path(analysis_root, "R", "cgm_time_semantics.R"))

arguments <- commandArgs(trailingOnly = TRUE)
config_path <- if (length(arguments) >= 1L) {
  normalizePath(arguments[[1]], mustWork = TRUE)
} else file.path(analysis_root, "config", "analysis_config.yaml")

config <- read_analysis_config(config_path)
clinical_registry <- clinical_metric_registry(config)
validate_clinical_metric_alignment(
  clinical_registry,
  config,
  read_data_contract(config)
)
metric_registry_provenance <- clinical_metric_manifest(config)
config$analysis$episodes$enabled_for_large_dataset <- FALSE
time_parameters <- validate_time_semantics_parameters(
  config$analysis$time_semantics
)
source_path <- resolve_config_path(
  config$datasets$aireadi$parquet_path,
  config$.config_path,
  must_work = TRUE
)
source_files <- parquet_sources(source_path)
if (!length(source_files)) {
  stop("No AI-READI Parquet files were found under: ", source_path)
}
result_root <- if (length(arguments) >= 2L) {
  normalizePath(arguments[[2]], mustWork = FALSE)
} else resolve_config_path(
  config$outputs$aireadi_priority_sensitivity_dir,
  config$.config_path,
  must_work = FALSE
)
run_id <- paste0(
  "aireadi-priority-sensitivities-",
  format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"),
  "-", Sys.getpid()
)
output_directory <- file.path(result_root, run_id)
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

message("Loading analytical and source-provenance columns from AI-READI...")
observations <- arrow::open_dataset(source_files, format = "parquet") |>
  dplyr::transmute(
    patient_id = as.character(.data$patient_id),
    timestamp = .data$timestamp,
    glucose_mg_dl = as.numeric(.data$glucose_mg_dl),
    glucose_censor = as.character(.data$glucose_censor),
    source_device_id = as.character(.data$source_device_id),
    transmitter_id = as.character(.data$transmitter_id),
    transmitter_time = as.numeric(.data$transmitter_time),
    source_timezone = as.character(.data$source_timezone),
    source_file = as.character(.data$source_file),
    source_record_index = as.numeric(.data$source_record_index)
  ) |>
  dplyr::collect()
setDT(observations)
input_record_count <- nrow(observations)
invalid_input_records <- observations[
  is.na(patient_id) | !nzchar(patient_id) |
    is.na(timestamp) | !is.finite(glucose_mg_dl),
  .N
]
observations <- observations[
  !is.na(patient_id) & nzchar(patient_id) &
    !is.na(timestamp) & is.finite(glucose_mg_dl)
]
observations[, `:=`(
  glucose_censor = tolower(fifelse(
    is.na(glucose_censor) | !nzchar(trimws(glucose_censor)),
    "missing_censor_metadata",
    trimws(glucose_censor)
  )),
  source_timezone = tolower(fifelse(
    is.na(source_timezone) | !nzchar(trimws(source_timezone)),
    "missing_source_timezone",
    trimws(source_timezone)
  )),
  source_file = fifelse(
    is.na(source_file) | !nzchar(trimws(source_file)),
    "missing_source_file",
    source_file
  ),
  transmitter_id = fifelse(
    is.na(transmitter_id) | !nzchar(trimws(transmitter_id)),
    "missing_transmitter",
    transmitter_id
  )
)]

# Source acquisition order and transmitter time reveal whether two rows with
# the same displayed instant are true duplicates. This audit never rewrites a
# timestamp. Participants with unresolved clock contradictions are excluded
# intact from the two timestamp-dependent sensitivity estimands.
if (observations[
  is.finite(source_record_index),
  anyDuplicated(.SD, by = c("patient_id", "source_file", "source_record_index"))
]) {
  stop("AI-READI source-record order is not unique within a source file.")
}
setorder(observations, patient_id, source_file, source_record_index)
observations[, previous_timestamp := shift(timestamp),
             by = .(patient_id, source_file)]
observations[, previous_transmitter_time := shift(transmitter_time),
             by = .(patient_id, source_file)]
observations[, previous_transmitter_id := shift(transmitter_id),
             by = .(patient_id, source_file)]
observations[, timestamp_delta_seconds :=
  as.numeric(timestamp) - as.numeric(previous_timestamp)]
observations[, transmitter_delta_seconds :=
  transmitter_time - previous_transmitter_time]
observations[, transmitter_comparable :=
  !is.na(previous_timestamp) &
    is.finite(transmitter_delta_seconds) &
    transmitter_id == previous_transmitter_id &
    transmitter_id != "missing_transmitter"]
observations[, clock_delta_discrepancy_seconds := fifelse(
  transmitter_comparable,
  timestamp_delta_seconds - transmitter_delta_seconds,
  NA_real_
)]
time_flagged_transitions <- observations[
  !is.na(previous_timestamp) &
    (timestamp_delta_seconds < 0 |
      (transmitter_comparable &
        abs(clock_delta_discrepancy_seconds) >
          time_parameters$discrepancy_detection_tolerance_seconds)),
  .(
    patient_id,
    source_record_index,
    previous_timestamp,
    timestamp,
    timestamp_delta_seconds,
    transmitter_delta_seconds,
    clock_delta_discrepancy_seconds,
    source_timezone_label = source_timezone,
    timestamp_reversal = timestamp_delta_seconds < 0,
    forward_transmitter = transmitter_comparable &
      transmitter_delta_seconds > 0,
    exclusionary_clock_discrepancy = transmitter_comparable &
      abs(clock_delta_discrepancy_seconds) >=
        time_parameters$exclusion_minimum_absolute_discrepancy_seconds,
    one_hour_clock_discrepancy = transmitter_comparable &
      abs(
        abs(clock_delta_discrepancy_seconds) -
          time_parameters$one_hour_target_seconds
      ) <= time_parameters$one_hour_tolerance_seconds
  )
]
time_flagged_transitions[, us_spring_dst_calendar_date_utc :=
  is_us_spring_dst_calendar_date_utc(timestamp)]
time_flagged_transitions[, us_fall_dst_calendar_date_utc :=
  is_us_fall_dst_calendar_date_utc(timestamp)]
time_flagged_transitions[, spring_dst_associated_signature :=
  timestamp_reversal & forward_transmitter &
    one_hour_clock_discrepancy &
    clock_delta_discrepancy_seconds < 0 &
    us_spring_dst_calendar_date_utc]
time_flagged_transitions[, fall_dst_associated_signature :=
  !timestamp_reversal & forward_transmitter &
    one_hour_clock_discrepancy &
    clock_delta_discrepancy_seconds > 0 &
    us_fall_dst_calendar_date_utc]
time_flagged_transitions[, dst_associated_signature :=
  spring_dst_associated_signature | fall_dst_associated_signature]
observations[, c(
  "previous_timestamp",
  "previous_transmitter_time",
  "previous_transmitter_id",
  "timestamp_delta_seconds",
  "transmitter_delta_seconds",
  "transmitter_comparable",
  "clock_delta_discrepancy_seconds"
) := NULL]

timestamp_groups <- observations[, .(
  records = .N,
  distinct_glucose_values = uniqueN(glucose_mg_dl),
  source_timezone_label = first(source_timezone)
), by = .(patient_id, timestamp)][records > 1L]
timestamp_groups[, timestamp_group_type := fifelse(
  distinct_glucose_values == 1L,
  "same_value_tie",
  "different_value_tie"
)]
timestamp_groups[, us_spring_dst_calendar_date_utc :=
  is_us_spring_dst_calendar_date_utc(timestamp)]
duplicate_groups <- timestamp_groups[
  timestamp_group_type == "same_value_tie"
]
conflict_groups <- timestamp_groups[
  timestamp_group_type == "different_value_tie"
]

time_participant_summary <- observations[, .(
  source_records = .N,
  source_timezone_label = first(source_timezone)
), by = patient_id]
flagged_by_participant <- time_flagged_transitions[, .(
  timestamp_reversals = sum(timestamp_reversal),
  reverse_with_forward_transmitter = sum(
    timestamp_reversal & forward_transmitter
  ),
  material_clock_discrepancies = .N,
  exclusionary_clock_discrepancies = sum(
    exclusionary_clock_discrepancy
  ),
  one_hour_clock_discrepancies = sum(one_hour_clock_discrepancy),
  spring_dst_associated_signatures = sum(
    spring_dst_associated_signature
  ),
  fall_dst_associated_signatures = sum(
    fall_dst_associated_signature
  ),
  dst_associated_signatures = sum(dst_associated_signature)
), by = patient_id]
ties_by_participant <- timestamp_groups[, .(
  tied_timestamp_groups = .N,
  same_value_ties = sum(timestamp_group_type == "same_value_tie"),
  different_value_ties = sum(timestamp_group_type == "different_value_tie")
), by = patient_id]
time_participant_summary <- merge(
  time_participant_summary,
  flagged_by_participant,
  by = "patient_id",
  all.x = TRUE
)
time_participant_summary <- merge(
  time_participant_summary,
  ties_by_participant,
  by = "patient_id",
  all.x = TRUE
)
time_count_columns <- c(
  "timestamp_reversals",
  "reverse_with_forward_transmitter",
  "material_clock_discrepancies",
  "exclusionary_clock_discrepancies",
  "one_hour_clock_discrepancies",
  "spring_dst_associated_signatures",
  "fall_dst_associated_signatures",
  "dst_associated_signatures",
  "tied_timestamp_groups",
  "same_value_ties",
  "different_value_ties"
)
for (column in time_count_columns) {
  set(time_participant_summary,
      which(is.na(time_participant_summary[[column]])),
      column,
      0L)
}
time_participant_summary[, any_clock_finding :=
  material_clock_discrepancies > 0L | tied_timestamp_groups > 0L]
time_participant_summary[, time_ineligible :=
  timestamp_reversals > 0L |
    exclusionary_clock_discrepancies > 0L |
    tied_timestamp_groups > 0L]
time_anomaly_patients <- time_participant_summary[
  time_ineligible == TRUE,
  patient_id
]
time_excluded_records <- observations[
  patient_id %chin% time_anomaly_patients,
  .N
]
time_semantics_dataset_summary <- data.table(
  source_records = nrow(observations),
  source_participants = uniqueN(observations$patient_id),
  flagged_clock_transitions = nrow(time_flagged_transitions),
  timestamp_reversals = sum(
    time_flagged_transitions$timestamp_reversal
  ),
  reverse_with_forward_transmitter = sum(
    time_flagged_transitions$timestamp_reversal &
      time_flagged_transitions$forward_transmitter
  ),
  exclusionary_clock_discrepancies = sum(
    time_flagged_transitions$exclusionary_clock_discrepancy
  ),
  one_hour_clock_discrepancies = sum(
    time_flagged_transitions$one_hour_clock_discrepancy
  ),
  spring_dst_associated_signatures = sum(
    time_flagged_transitions$spring_dst_associated_signature
  ),
  fall_dst_associated_signatures = sum(
    time_flagged_transitions$fall_dst_associated_signature
  ),
  dst_associated_signatures = sum(
    time_flagged_transitions$dst_associated_signature
  ),
  tied_timestamp_groups = nrow(timestamp_groups),
  same_value_ties = nrow(duplicate_groups),
  different_value_ties = nrow(conflict_groups),
  participants_with_any_clock_finding = sum(
    time_participant_summary$any_clock_finding
  ),
  minor_discrepancy_only_participants = sum(
    time_participant_summary$any_clock_finding &
      !time_participant_summary$time_ineligible
  ),
  time_ineligible_participants = length(time_anomaly_patients),
  excluded_participant_records = time_excluded_records,
  action = "exclude_affected_participant_from_timestamp_dependent_estimands",
  timestamp_repair_applied = FALSE
)
time_calendar_summary <- timestamp_groups[, .(
  tied_timestamp_groups = .N,
  same_value_ties = sum(timestamp_group_type == "same_value_tie"),
  different_value_ties = sum(
    timestamp_group_type == "different_value_tie"
  ),
  participants = uniqueN(patient_id),
  first_utc = min(timestamp),
  last_utc = max(timestamp)
), by = .(
  date_utc = as.Date(timestamp, tz = "UTC"),
  source_timezone_label
)]

canonical <- observations[
  !patient_id %chin% time_anomaly_patients,
  .(
    patient_id,
    timestamp,
    glucose_mg_dl,
    glucose_censor,
    source_device_id,
    source_timezone
  )
]
sensor_values <- sort(unique(canonical[
  !is.na(source_device_id) & nzchar(trimws(source_device_id)),
  source_device_id
]))
sensor_codes <- sprintf("sensor_asset_%02d", seq_along(sensor_values))
canonical[, sensor_asset := sensor_codes[match(
  source_device_id,
  sensor_values
)]]
canonical[is.na(sensor_asset), sensor_asset := "missing_sensor_asset"]
setorder(canonical, patient_id, timestamp)

canonical[, canonical_bin_start := canonical_bin_start(
  timestamp,
  config$analysis$binning
)]
bin_collision_groups <- canonical[, .(
  records_in_bin = .N,
  first_timestamp = min(timestamp),
  last_timestamp = max(timestamp),
  minimum_glucose_mg_dl = min(glucose_mg_dl),
  maximum_glucose_mg_dl = max(glucose_mg_dl)
), by = .(patient_id, canonical_bin_start)][records_in_bin > 1L]
collision_patients <- unique(bin_collision_groups$patient_id)
complete_canonical <- canonical[!patient_id %chin% collision_patients]
complete_participants <- uniqueN(complete_canonical$patient_id)
if (!complete_participants) {
  stop(
    "No collision-free participants remain for COMPLETE-003; no record was adjudicated.",
    call. = FALSE
  )
}
complete003_eligibility <- data.table(
  source_participants = uniqueN(observations$patient_id),
  source_records = nrow(observations),
  excluded_time_anomaly_participants = length(time_anomaly_patients),
  excluded_time_anomaly_participant_records = time_excluded_records,
  time_eligible_participants = uniqueN(canonical$patient_id),
  time_eligible_records = nrow(canonical),
  bin_collision_groups = nrow(bin_collision_groups),
  bin_collision_records = sum(bin_collision_groups$records_in_bin),
  excluded_collision_participants = length(collision_patients),
  excluded_collision_participant_records = canonical[
    patient_id %chin% collision_patients,
    .N
  ],
  eligible_collision_free_participants = complete_participants,
  eligible_collision_free_records = nrow(complete_canonical)
)
complete003_eligibility[, `:=`(
  pct_participants_eligible = 100 * eligible_collision_free_participants /
    source_participants,
  pct_records_eligible = 100 * eligible_collision_free_records /
    source_records
)]

canonical_data <- as.data.frame(
  canonical[, .(patient_id, timestamp, glucose_mg_dl)],
  stringsAsFactors = FALSE
)
complete_data <- as.data.frame(
  complete_canonical[, .(
    patient_id,
    timestamp,
    glucose_mg_dl,
    glucose_censor,
    sensor_asset,
    source_timezone
  )],
  stringsAsFactors = FALSE
)
message(
  "Running VALUE-005 on ",
  format(nrow(canonical_data), big.mark = ","),
  " time-eligible observations; ",
  format(length(time_anomaly_patients), big.mark = ","),
  " participants are excluded intact for unresolved clock contradictions..."
)
value005 <- run_value005_sensitivity_data_frame(
  canonical_data,
  config,
  report_record_coverage = FALSE
)

message(
  "Running COMPLETE-003 on ",
  format(complete_participants, big.mark = ","),
  " time-eligible, collision-free participants; ",
  format(length(collision_patients), big.mark = ","),
  " participants are reported as ineligible without record adjudication..."
)
complete003 <- run_complete003_selective_missingness_data_frame(
  complete_data,
  config,
  device_col = "sensor_asset",
  glucose_state_col = "glucose_censor",
  source_timezone_col = "source_timezone",
  retain_transitions = FALSE
)

quantile_or_na <- function(values, probability) {
  values <- values[is.finite(values)]
  if (!length(values)) return(NA_real_)
  as.numeric(stats::quantile(
    values,
    probability,
    names = FALSE,
    type = 7
  ))
}

metric_changes <- as.data.table(value005$metric_changes)
metric_changes_for_summary <- metric_changes[metric != "record_coverage_pct"]
value005_metric_summary <- metric_changes_for_summary[, .(
  participants = .N,
  comparable_participants = sum(
    is.finite(primary) & is.finite(sensitivity)
  ),
  sensitivity_missing_participants = sum(sensitivity_missing, na.rm = TRUE),
  mean_delta = mean(delta_sensitivity_minus_primary, na.rm = TRUE),
  median_delta = median(delta_sensitivity_minus_primary, na.rm = TRUE),
  p05_delta = quantile_or_na(delta_sensitivity_minus_primary, 0.05),
  p95_delta = quantile_or_na(delta_sensitivity_minus_primary, 0.95),
  median_absolute_delta = median(absolute_delta, na.rm = TRUE),
  p95_absolute_delta = quantile_or_na(absolute_delta, 0.95),
  maximum_absolute_delta = max(absolute_delta, na.rm = TRUE)
), by = metric]

policy_impact <- as.data.table(value005$policy_impact)
logical_flags <- names(policy_impact)[vapply(
  policy_impact,
  is.logical,
  logical(1)
)]
value005_flag_summary <- rbindlist(lapply(logical_flags, function(flag) {
  values <- policy_impact[[flag]]
  data.table(
    flag = flag,
    participants_with_nonmissing_flag = sum(!is.na(values)),
    participants_flagged = sum(values, na.rm = TRUE),
    pct_flagged = if (sum(!is.na(values))) {
      100 * mean(values, na.rm = TRUE)
    } else NA_real_
  )
}))
crossing_columns <- c(
  "tir70_crossing",
  "cv36_crossing",
  "tbr70_target_crossing",
  "tbr54_target_crossing"
)
value005_crossing_summary <- rbindlist(lapply(crossing_columns, function(column) {
  counts <- table(policy_impact[[column]], useNA = "no")
  levels <- c("none", setdiff(names(counts), "none"))
  data.table(
    target = column,
    crossing = levels,
    participants = as.integer(counts[levels])
  )[is.na(participants), participants := 0L]
}))

participant_summary <- as.data.table(complete003$participant_summary)
complete003_overall <- data.table(
  eligible_transitions = sum(participant_summary$eligible_transitions),
  gap_onsets = sum(participant_summary$gap_onsets),
  gap_onset_risk_pct = if (sum(participant_summary$eligible_transitions)) {
    100 * sum(participant_summary$gap_onsets) /
      sum(participant_summary$eligible_transitions)
  } else NA_real_,
  missing_expected_slots = sum(participant_summary$missing_expected_slots),
  affected_participants = sum(participant_summary$gap_onsets > 0),
  participants = nrow(participant_summary)
)

canonical_participants <- uniqueN(canonical$patient_id)
expected_transitions <- nrow(complete_canonical) - complete_participants
boundary_values <- validate_value005_parameters(
  config$analysis$value005_sensitivity
)$boundary_values_mg_dl
expected_boundary_candidates <- sum(
  canonical$glucose_mg_dl %in% boundary_values
)
stratified <- as.data.table(complete003$stratified_gap_rates)
stratified_reconciliation <- stratified[, .(
  eligible_transitions = sum(eligible_transitions),
  gap_onsets = sum(gap_onsets)
), by = variable]
expected_stratifications <- c(
  "preceding_glucose_range",
  "hour_utc",
  "time_period_utc",
  "preceding_rate_band",
  "device",
  "preceding_censor_state",
  "preceding_value_semantics",
  "source_timezone_label"
)
range_partition_valid <- function(metrics) {
  metrics <- as.data.table(metrics)
  all(abs(
    metrics$tbr_70_pct + metrics$tir_70_180_pct + metrics$tar_180_pct - 100
  ) < 1e-8)
}
reconstructed_input_count <- nrow(canonical) + time_excluded_records +
  invalid_input_records
validation_checks <- list(
  all_input_records_reconciled = reconstructed_input_count == input_record_count,
  time_screen_participant_count_reconciles =
    canonical_participants + length(time_anomaly_patients) ==
      uniqueN(observations$patient_id),
  time_anomaly_participants_excluded_intact =
    !any(canonical$patient_id %chin% time_anomaly_patients),
  every_tied_timestamp_participant_is_time_ineligible = all(
    unique(timestamp_groups$patient_id) %chin% time_anomaly_patients
  ),
  every_severe_clock_participant_is_time_ineligible = all(
    unique(time_flagged_transitions[
      timestamp_reversal | exclusionary_clock_discrepancy,
      patient_id
    ]) %chin% time_anomaly_patients
  ),
  canonical_patient_timestamps_unique = !anyDuplicated(
    canonical,
    by = c("patient_id", "timestamp")
  ),
  canonical_values_within_declared_range = all(
    canonical$glucose_mg_dl >= config$analysis$glucose$valid_min &
      canonical$glucose_mg_dl <= config$analysis$glucose$valid_max
  ),
  canonical_censor_mappings_are_consistent =
    all(canonical[glucose_censor == "low", glucose_mg_dl] ==
      config$analysis$glucose$primary_censor_mapping$low) &&
    all(canonical[glucose_censor == "high", glucose_mg_dl] ==
      config$analysis$glucose$primary_censor_mapping$high),
  sensor_assets_are_pseudonymized = all(grepl(
    "^(sensor_asset_[0-9]{2,}|missing_sensor_asset)$",
    canonical$sensor_asset
  )),
  value005_candidate_count_reconciles =
    value005$prevalence$boundary_candidates == expected_boundary_candidates,
  value005_all_candidates_assessed =
    value005$prevalence$unassessed_boundary_candidates == 0,
  value005_primary_metrics_cover_all_participants =
    nrow(value005$primary_metrics) == canonical_participants,
  value005_record_coverage_intentionally_not_estimated =
    all(is.na(value005$primary_metrics$record_coverage_pct)) &&
      all(is.na(value005$sensitivity_metrics$record_coverage_pct)),
  value005_primary_range_partition_sums_to_100 =
    range_partition_valid(value005$primary_metrics),
  value005_sensitivity_range_partition_sums_to_100 =
    range_partition_valid(value005$sensitivity_metrics),
  complete003_eligibility_reconciles =
    complete_participants + length(collision_patients) ==
      canonical_participants,
  complete003_analysis_subset_has_no_bin_collisions = !anyDuplicated(
    complete_canonical,
    by = c("patient_id", "canonical_bin_start")
  ),
  complete003_transition_count_reconciles =
    complete003$input_coverage$eligible_transitions == expected_transitions,
  complete003_participant_count_reconciles =
    nrow(complete003$participant_summary) == complete_participants,
  complete003_every_stratification_reconciles = all(
    stratified_reconciliation$eligible_transitions == expected_transitions &
      stratified_reconciliation$gap_onsets == complete003_overall$gap_onsets
  ),
  complete003_expected_stratifications_present = setequal(
    stratified_reconciliation$variable,
    expected_stratifications
  ),
  complete003_transitions_not_retained_in_memory = is.null(
    complete003$transitions
  )
)
if (!all(unlist(validation_checks, use.names = FALSE))) {
  failed <- names(validation_checks)[
    !unlist(validation_checks, use.names = FALSE)
  ]
  yaml::write_yaml(list(
    status = "failed",
    failed_checks = failed,
    checks = validation_checks
  ), file.path(output_directory, "validation_summary.yaml"))
  stop("AI-READI priority sensitivity validation failed: ",
       paste(failed, collapse = ", "))
}

message("Writing validated aggregate and patient-level outputs...")
arrow::write_parquet(
  value005$boundary_context,
  file.path(output_directory, "value005_boundary_context.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  time_participant_summary,
  file.path(output_directory, "time_semantics_participant_summary.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  time_flagged_transitions,
  file.path(output_directory, "time_semantics_flagged_transitions.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  timestamp_groups,
  file.path(output_directory, "time_semantics_timestamp_tie_groups.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  value005$isolated_findings,
  file.path(output_directory, "value005_isolated_findings.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  value005$participant_burden,
  file.path(output_directory, "value005_participant_burden.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  value005$primary_metrics,
  file.path(output_directory, "value005_primary_metrics.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  value005$sensitivity_metrics,
  file.path(output_directory, "value005_sensitivity_metrics.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  value005$metric_changes,
  file.path(output_directory, "value005_metric_changes.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  value005$policy_impact,
  file.path(output_directory, "value005_policy_impact.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  complete003$participant_summary,
  file.path(output_directory, "complete003_participant_summary.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  complete003$participant_stratum_risk,
  file.path(output_directory, "complete003_participant_stratum_risk.parquet"),
  compression = config$outputs$compression
)
arrow::write_parquet(
  bin_collision_groups,
  file.path(output_directory, "complete003_bin_collision_groups.parquet"),
  compression = config$outputs$compression
)

fwrite(as.data.table(value005$prevalence),
       file.path(output_directory, "value005_prevalence.csv"))
fwrite(value005_metric_summary,
       file.path(output_directory, "value005_metric_summary.csv"))
fwrite(value005_flag_summary,
       file.path(output_directory, "value005_flag_summary.csv"))
fwrite(value005_crossing_summary,
       file.path(output_directory, "value005_target_crossing_summary.csv"))
fwrite(as.data.table(complete003$estimand),
       file.path(output_directory, "complete003_estimand.csv"))
fwrite(as.data.table(complete003$input_coverage),
       file.path(output_directory, "complete003_input_coverage.csv"))
fwrite(complete003_eligibility,
       file.path(output_directory, "complete003_eligibility_summary.csv"))
fwrite(complete003_overall,
       file.path(output_directory, "complete003_overall.csv"))
fwrite(stratified,
       file.path(output_directory, "complete003_stratified_gap_rates.csv"))
fwrite(as.data.table(complete003$diagnostic_signals),
       file.path(output_directory, "complete003_diagnostic_signals.csv"))
fwrite(time_semantics_dataset_summary,
       file.path(output_directory, "time_semantics_dataset_summary.csv"))
fwrite(time_calendar_summary,
       file.path(output_directory, "time_semantics_calendar_summary.csv"))
fwrite(data.table(
  source_participants = uniqueN(observations$patient_id),
  source_records = nrow(observations),
  excluded_time_anomaly_participants = length(time_anomaly_patients),
  excluded_time_anomaly_participant_records = time_excluded_records,
  eligible_participants = canonical_participants,
  eligible_records = nrow(canonical),
  action = "exclude_affected_participant_intact",
  timestamp_repair_applied = FALSE
), file.path(output_directory, "value005_eligibility_summary.csv"))
fwrite(canonical[, .(
  records = .N,
  participants = uniqueN(patient_id),
  low_censored_records = sum(glucose_censor == "low"),
  high_censored_records = sum(glucose_censor == "high")
), by = .(sensor_asset, source_timezone)],
file.path(output_directory, "source_sensor_asset_profile.csv"))

input_manifest <- data.table(
  source_file = basename(source_files),
  size_bytes = as.numeric(file.info(source_files)$size),
  modified_utc = format(
    file.info(source_files)$mtime,
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  ),
  md5 = unname(tools::md5sum(source_files))
)
fwrite(input_manifest, file.path(output_directory, "input_file_manifest.csv"))

validation_summary <- list(
  status = "passed",
  checks = validation_checks,
  numeric_diagnostics = list(
    input_record_count = input_record_count,
    invalid_input_records = invalid_input_records,
    time_eligible_record_count = nrow(canonical),
    time_eligible_participant_count = canonical_participants,
    time_anomaly_participants_excluded = length(time_anomaly_patients),
    time_anomaly_participant_records_excluded = time_excluded_records,
    flagged_clock_transitions = nrow(time_flagged_transitions),
    timestamp_reversals = sum(time_flagged_transitions$timestamp_reversal),
    one_hour_clock_discrepancies = sum(
      time_flagged_transitions$one_hour_clock_discrepancy
    ),
    exclusionary_clock_discrepancies = sum(
      time_flagged_transitions$exclusionary_clock_discrepancy
    ),
    spring_dst_associated_signatures = sum(
      time_flagged_transitions$spring_dst_associated_signature
    ),
    fall_dst_associated_signatures = sum(
      time_flagged_transitions$fall_dst_associated_signature
    ),
    dst_associated_signatures = sum(
      time_flagged_transitions$dst_associated_signature
    ),
    tied_timestamp_groups = nrow(timestamp_groups),
    same_value_ties = nrow(duplicate_groups),
    different_value_ties = nrow(conflict_groups),
    value005_boundary_candidates = value005$prevalence$boundary_candidates,
    value005_isolated_candidates =
      value005$prevalence$isolated_boundary_candidates,
    value005_affected_participants =
      value005$prevalence$affected_participants,
    complete003_bin_collision_groups = nrow(bin_collision_groups),
    complete003_bin_collision_records =
      sum(bin_collision_groups$records_in_bin),
    complete003_excluded_collision_participants =
      length(collision_patients),
    complete003_eligible_participants = complete_participants,
    complete003_eligible_records = nrow(complete_canonical),
    complete003_eligible_transitions =
      complete003_overall$eligible_transitions,
    complete003_gap_onsets = complete003_overall$gap_onsets,
    complete003_gap_onset_risk_pct =
      complete003_overall$gap_onset_risk_pct,
    complete003_missing_expected_slots =
      complete003_overall$missing_expected_slots
  )
)
yaml::write_yaml(
  validation_summary,
  file.path(output_directory, "validation_summary.yaml")
)

output_files <- sort(list.files(output_directory, full.names = TRUE))
output_files <- output_files[basename(output_files) != "run_manifest.yaml"]
output_manifest <- data.table(
  output_file = basename(output_files),
  size_bytes = as.numeric(file.info(output_files)$size),
  md5 = unname(tools::md5sum(output_files))
)
fwrite(output_manifest, file.path(output_directory, "output_file_manifest.csv"))

run_manifest <- list(
  run_id = run_id,
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  status = "passed",
  dataset = "AI-READI v3 complete CGM cohort",
  source_device_scope = paste(
    "Dexcom G6 collection; source_device_id is treated as a collection",
    "sensor asset and is masked to a deterministic sensor_asset code."
  ),
  analytical_input = list(
    input_records = input_record_count,
    invalid_records = invalid_input_records,
    source_participants = uniqueN(observations$patient_id),
    time_eligible_records = nrow(canonical),
    time_eligible_participants = canonical_participants,
    time_anomaly_participants_excluded = length(time_anomaly_patients),
    timestamp_screening_policy = paste(
      "Exclude an affected participant intact when source acquisition order,",
      "timestamp order, a one-hour transmitter-clock discrepancy, or",
      "same-timestamp ties create an unresolved contradiction; do not select",
      "a tie winner. Sub-minute jitter is reported but is not exclusionary."
    ),
    timestamp_repair_applied = FALSE
  ),
  estimand_boundaries = list(
    time_semantics = paste(
      "Timestamp deltas are compared with same-transmitter deltas in source",
      "record order. A one-hour discrepancy on the U.S. spring or fall DST",
      "calendar date is an association only and does not prove mechanism."
    ),
    value005 = paste(
      "Three ordered readings before and three after; primary retains",
      "isolated 39/401 values and sensitivity excludes them."
    ),
    complete003 = complete003$estimand$interpretation,
    complete003_analysis_population = paste(
      "Clock-contradictory participants were excluded intact before analysis.",
      "Participants with any multiple-readings-in-one-canonical-bin group",
      "were reported as ineligible and excluded from COMPLETE-003 only;",
      "no record in a collision group was selected or modified."
    ),
    record_coverage = paste(
      "Not estimated because this external-cohort run did not declare one",
      "common analysis-window denominator across participants."
    ),
    hour_of_day = paste(
      "Computed in UTC and must not be interpreted as local circadian time."
    ),
    source_timezone = paste(
      "The source PST/CST header labels are used only as descriptive strata;",
      "they are not IANA zones and are not used for daylight-saving-aware",
      "local-time reconstruction."
    ),
    censor_state = paste(
      "The preserved Low/High source state is analyzed separately from the",
      "numeric 39/401 mg/dL mapping. This source-state decomposition was",
      "post hoc and the resulting nested rule-stratum flags are not",
      "independent findings."
    )
  ),
  versions = list(
    analysis_project = config$project$version,
    checklist = read_quality_checklist(config)$checklist$version,
    clinical_metric_registry = metric_registry_provenance$version,
    R = R.version.string,
    arrow = as.character(utils::packageVersion("arrow")),
    dplyr = as.character(utils::packageVersion("dplyr")),
    data_table = as.character(utils::packageVersion("data.table"))
  ),
  source_checksums = list(
    analysis_config = unname(tools::md5sum(config_path)),
    checklist = unname(tools::md5sum(resolve_config_path(
      config$project$checklist_path,
      config$.config_path,
      must_work = TRUE
    ))),
    clinical_metric_registry = metric_registry_provenance$md5,
    conversion_manifest = unname(tools::md5sum(file.path(
      source_path,
      "conversion_manifest.yaml"
    )))
  ),
  validation_summary = "validation_summary.yaml",
  input_file_manifest = "input_file_manifest.csv",
  output_file_manifest = "output_file_manifest.csv",
  clinical_metric_registry = metric_registry_provenance,
  privacy_note = paste(
    "Patient-level outputs retain deidentified AI-READI participant keys and",
    "must remain governed by dataset terms and release review."
  )
)
yaml::write_yaml(run_manifest, file.path(output_directory, "run_manifest.yaml"))

value_prevalence <- as.data.table(value005$prevalence)
value_semantics <- stratified[variable == "preceding_value_semantics"]
format_semantic_risk <- function(target_level) {
  row <- value_semantics[level == target_level]
  if (!nrow(row)) return("not estimable")
  paste0(
    format(round(row$gap_onset_risk_pct[[1]], 4), nsmall = 4),
    "% (",
    format(row$gap_onsets[[1]], big.mark = ","),
    "/",
    format(row$eligible_transitions[[1]], big.mark = ","),
    ")"
  )
}
summary_lines <- c(
  "# AI-READI VALUE-005 and COMPLETE-003 sensitivity analysis",
  "",
  "## Validated scope",
  "",
  paste0(
    "The complete AI-READI v3 CGM cohort contributed ",
    format(input_record_count, big.mark = ","),
    " source observations from ",
    format(uniqueN(observations$patient_id), big.mark = ","),
    " participants. The timestamp-dependent estimands retained ",
    format(nrow(canonical), big.mark = ","),
    " observations from ",
    format(canonical_participants, big.mark = ","),
    " participants after conservative provenance screening."
  ),
  "",
  "## Timestamp provenance screen",
  "",
  paste0(
    format(length(time_anomaly_patients), big.mark = ","),
    " participants had unresolved temporal contradictions and were excluded",
    " intact; no timestamp was repaired and no tied record was selected."
  ),
  paste0(
    format(nrow(time_flagged_transitions), big.mark = ","),
    " acquisition-order clock discrepancies included ",
    format(sum(time_flagged_transitions$timestamp_reversal), big.mark = ","),
    " timestamp reversals; ",
    format(sum(time_flagged_transitions$dst_associated_signature), big.mark = ","),
    " had a one-hour association with a U.S. spring or fall DST calendar date; ",
    format(sum(!time_flagged_transitions$exclusionary_clock_discrepancy),
      big.mark = ","),
    " below-threshold discrepancies were reported without exclusion."
  ),
  paste0(
    format(nrow(timestamp_groups), big.mark = ","),
    " tied timestamp groups comprised ",
    format(nrow(duplicate_groups), big.mark = ","),
    " same-value and ",
    format(nrow(conflict_groups), big.mark = ","),
    " different-value pairs. This association does not prove the conversion",
    " mechanism."
  ),
  "",
  "## VALUE-005",
  "",
  paste0(
    "The ordered-neighbor rule assessed ",
    format(value_prevalence$boundary_candidates, big.mark = ","),
    " boundary candidates. ",
    format(value_prevalence$isolated_boundary_candidates, big.mark = ","),
    " were isolated and affected ",
    format(value_prevalence$affected_participants, big.mark = ","),
    " participants."
  ),
  paste0(
    "Exclusion left ",
    sum(policy_impact$sensitivity_no_numeric_observations, na.rm = TRUE),
    " participants without numeric observations; ",
    sum(policy_impact$any_consensus_crossing, na.rm = TRUE),
    " crossed at least one prespecified consensus target."
  ),
  "",
  "## COMPLETE-003",
  "",
  paste0(
    format(complete003_overall$gap_onsets, big.mark = ","),
    " of ",
    format(complete003_overall$eligible_transitions, big.mark = ","),
    " eligible transitions (",
    format(round(complete003_overall$gap_onset_risk_pct, 3), nsmall = 3),
    "%) preceded one or more missing canonical five-minute slots."
  ),
  paste0(
    format(complete_participants, big.mark = ","),
    " participants were eligible for this analysis; ",
    format(length(collision_patients), big.mark = ","),
    " participants with unresolved within-bin collisions were reported and",
    " excluded without record adjudication."
  ),
  paste0(
    nrow(complete003$diagnostic_signals),
    " rule-stratum flags were detected across nested stratifications; the",
    " source-state decomposition was post hoc, and the flags are not",
    " independent findings."
  ),
  paste0(
    "Gap-onset risk after a preserved Low censor state was ",
    format_semantic_risk("low_censored_boundary"),
    "; after an uncensored numeric value below 54 mg/dL it was ",
    format_semantic_risk("uncensored_numeric_lt54"),
    "."
  ),
  "",
  "## Interpretation boundary",
  "",
  paste(
    "These results demonstrate complete-cohort screening and descriptive",
    "sensitivity in one curated Dexcom G6 cohort. They do not establish the",
    "timestamp-conversion mechanism, physiological truth, causal missingness,",
    "local circadian effects, or generalization to the unresolved VHA layers."
  )
)
writeLines(summary_lines, file.path(output_directory, "analysis_summary.md"))

# Refresh the output manifest after the human-readable summary exists. The
# manifest excludes itself and the run manifest to avoid self-referential
# checksums.
output_files <- sort(list.files(output_directory, full.names = TRUE))
output_files <- output_files[!basename(output_files) %in% c(
  "output_file_manifest.csv",
  "run_manifest.yaml"
)]
output_manifest <- data.table(
  output_file = basename(output_files),
  size_bytes = as.numeric(file.info(output_files)$size),
  md5 = unname(tools::md5sum(output_files))
)
fwrite(output_manifest, file.path(output_directory, "output_file_manifest.csv"))

dir.create(result_root, recursive = TRUE, showWarnings = FALSE)
yaml::write_yaml(list(
  run_id = run_id,
  output_directory = normalizePath(output_directory),
  run_manifest = file.path(normalizePath(output_directory), "run_manifest.yaml"),
  validation_summary = file.path(
    normalizePath(output_directory),
    "validation_summary.yaml"
  )
), file.path(result_root, "latest_run.yaml"))

cat("AI-READI priority sensitivities passed\n")
cat("Output:", normalizePath(output_directory), "\n")
