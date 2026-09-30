#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))

config <- read_analysis_config(file.path(
  analysis_root,
  "config",
  "analysis_config.yaml"
))
validate_patient_pairing_policy(config)
contract <- read_data_contract(config)
stopifnot(isTRUE(validate_patient_pairing_contract(config, contract)))

drifted_contract <- contract
drifted_contract$layers$patient_metrics$pairing_contract$raw_only_policy <-
  "silently_drop"
contract_drift_error <- tryCatch({
  validate_patient_pairing_contract(config, drifted_contract)
  NULL
}, error = identity)
stopifnot(
  inherits(contract_drift_error, "error"),
  grepl("differ", conditionMessage(contract_drift_error))
)

make_metrics <- function(patient_ids, offsets = seq_along(patient_ids)) {
  output <- data.frame(
    patient_id = patient_ids,
    stringsAsFactors = FALSE
  )
  for (metric in metric_column_names()) {
    output[[metric]] <- as.numeric(offsets)
  }
  output$n_records <- 100L + as.integer(offsets)
  output$active_days <- 10L + as.integer(offsets)
  output$record_coverage_pct <- 50 + offsets
  output$mean_glucose <- 120 + offsets
  output$median_glucose <- 118 + offsets
  output$sd_glucose <- 30 + offsets
  output$cv_pct <- 25 + offsets
  output$gmi <- 6 + offsets / 10
  output$tir_70_180_pct <- 60 + offsets
  output$titr_70_140_pct <- 40 + offsets
  output$tbr_70_pct <- 2 + offsets / 10
  output$tbr_54_pct <- 0.5 + offsets / 100
  output$tar_180_pct <- 30 - offsets
  output$tar_250_pct <- 10 - offsets / 10
  output
}

raw <- make_metrics(c("P1", "P2"), c(1, 2))
cleaned <- make_metrics("P1", 3)
changes <- make_metric_changes(raw, cleaned)

stopifnot(
  nrow(changes$wide) == 2L,
  identical(
    changes$wide$pair_status[match(c("P1", "P2"), changes$wide$patient_id)],
    c("paired", "raw_only")
  ),
  identical(validate_patient_pairing_integrity(changes$wide, config), TRUE),
  nrow(changes$long) == 2L * length(metric_column_names()),
  all(changes$long$pair_status[changes$long$patient_id == "P2"] == "raw_only"),
  all(is.na(changes$long$delta[changes$long$patient_id == "P2"]))
)

impact <- derive_clinical_impact(changes$wide, config)
stopifnot(
  all(c(
    "delta_n_records",
    "delta_active_days",
    "delta_record_coverage_pp",
    "delta_median_glucose_mg_dl",
    "delta_sd_glucose_mg_dl",
    "delta_titr_pp",
    "delta_tar180_pp",
    "delta_tar250_pp"
  ) %in% names(impact)),
  impact$pair_status[impact$patient_id == "P2"] == "raw_only",
  is.na(impact$delta_tir_pp[impact$patient_id == "P2"])
)

metric_summary <- summarise_metric_changes(changes$long, config)
tir_summary <- metric_summary[
  metric_summary$metric == "tir_70_180_pct",
  ,
  drop = FALSE
]
stopifnot(
  tir_summary$n_patients == 1L,
  tir_summary$raw_available_n == 2L,
  tir_summary$cleaned_available_n == 1L,
  tir_summary$raw_only_n == 1L,
  tir_summary$cleaned_only_n == 0L,
  isTRUE(all.equal(tir_summary$raw_mean, raw$tir_70_180_pct[[1]])),
  isTRUE(all.equal(tir_summary$cleaned_mean, cleaned$tir_70_180_pct[[1]]))
)

threshold_summary <- summarise_clinical_flags(
  impact,
  config$analysis$bootstrap$confidence_level
)
stopifnot(
  all(threshold_summary$total == 1L),
  !any(threshold_summary$outcome %in% c(
    "raw_metric_available",
    "cleaned_metric_available"
  ))
)

anchors <- data.frame(
  patient_id = c("P1", "P2"),
  window_start = as.POSIXct(
    c("2026-01-01", "2026-01-01"),
    tz = "UTC"
  ),
  window_end = as.POSIXct(
    c("2026-06-30", "2026-06-30"),
    tz = "UTC"
  )
)
flow <- summarise_patient_analysis_flow(anchors, raw, cleaned, changes$wide)
flow_count <- setNames(flow$participant_count, flow$stage)
stopifnot(
  flow_count[["raw_anchored_population"]] == 2L,
  flow_count[["raw_metric_computable"]] == 2L,
  flow_count[["cleaned_metric_computable"]] == 1L,
  flow_count[["paired_metric_computable"]] == 1L,
  flow_count[["raw_only_metric_computable"]] == 1L,
  flow_count[["cleaned_only_metric_computable"]] == 0L
)

cleaned_only <- make_metric_changes(raw, make_metrics(c("P1", "P3"), c(3, 4)))
cleaned_only_error <- tryCatch({
  validate_patient_pairing_integrity(cleaned_only$wide, config)
  NULL
}, error = identity)
stopifnot(
  inherits(cleaned_only_error, "error"),
  grepl("lineage review", conditionMessage(cleaned_only_error))
)

duplicate_issue_error <- tryCatch({
  summarise_issue_relationships(
    impact,
    data.frame(
      patient_id = c("P1", "P1"),
      proportion_removed = c(0.1, 0.1)
    )
  )
  NULL
}, error = identity)
stopifnot(
  inherits(duplicate_issue_error, "error"),
  grepl("participant grain", conditionMessage(duplicate_issue_error))
)

cat("Patient-impact pairing and attrition test passed\n")
