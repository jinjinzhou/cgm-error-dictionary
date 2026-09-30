#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))

config_path <- file.path(analysis_root, "config", "analysis_config.yaml")
config <- read_analysis_config(config_path)
contract <- read_data_contract(config)
registry <- clinical_metric_registry(config)

stopifnot(
  isTRUE(validate_clinical_metric_registry(registry)),
  isTRUE(validate_clinical_metric_alignment(registry, config, contract)),
  identical(
    metric_registry_output_fields(registry, contract_only = TRUE),
    metric_column_names()
  )
)

# Boundary fixture: every value is selected to test an inclusive or exclusive
# endpoint. The primary estimand is the proportion of finite retained readings.
boundary_values <- c(53, 54, 69, 70, 140, 180, 181, 250, 251)
boundary_fixture <- data.frame(
  patient_id = rep("P_BOUNDARY", length(boundary_values)),
  timestamp = seq(
    as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
    by = "5 min",
    length.out = length(boundary_values)
  ),
  glucose_mg_dl = boundary_values,
  stringsAsFactors = FALSE
)
test_config <- config
test_config$analysis$window$days <- 1

data_frame_metrics <- compute_patient_metrics_data_frame(
  boundary_fixture,
  test_config,
  include_episodes = FALSE,
  dataset_label = "boundary_fixture"
)
expected_percent <- function(n) 100 * n / length(boundary_values)
stopifnot(
  isTRUE(all.equal(data_frame_metrics$tir_70_180_pct, expected_percent(3))),
  isTRUE(all.equal(data_frame_metrics$titr_70_140_pct, expected_percent(2))),
  isTRUE(all.equal(data_frame_metrics$tbr_70_pct, expected_percent(3))),
  isTRUE(all.equal(data_frame_metrics$tbr_54_pct, expected_percent(1))),
  isTRUE(all.equal(data_frame_metrics$tar_180_pct, expected_percent(3))),
  isTRUE(all.equal(data_frame_metrics$tar_250_pct, expected_percent(1))),
  isTRUE(all.equal(
    data_frame_metrics$tbr_70_pct +
      data_frame_metrics$tir_70_180_pct +
      data_frame_metrics$tar_180_pct,
    100
  )),
  data_frame_metrics$tbr_54_pct <= data_frame_metrics$tbr_70_pct,
  data_frame_metrics$tar_250_pct <= data_frame_metrics$tar_180_pct
)

expected_mean <- mean(boundary_values)
expected_gmi <- 3.31 + 0.02392 * expected_mean
stopifnot(
  isTRUE(all.equal(data_frame_metrics$mean_glucose, expected_mean)),
  isTRUE(all.equal(data_frame_metrics$gmi, expected_gmi)),
  identical(data_frame_metrics$estimand_id, "reading_proportion"),
  identical(data_frame_metrics$metric_configuration_version, "0.2.0"),
  identical(
    data_frame_metrics$clinical_population_profile_id,
    "nonpregnant_adults_general"
  ),
  identical(
    data_frame_metrics$coverage_measure_id,
    "expected_reading_count_ratio"
  ),
  is.na(data_frame_metrics$represented_minutes),
  is.na(data_frame_metrics$maximum_gap_minutes),
  data_frame_metrics$n_contributing_values == length(boundary_values)
)

# Arrow and in-memory paths must agree on every governed numerical metric.
temporary_root <- tempfile("clinical-metric-registry-test-")
dir.create(temporary_root, recursive = TRUE)
boundary_dataset <- arrow::arrow_table(data.frame(
  patient_id = boundary_fixture$patient_id,
  timestamp_text = format(
    boundary_fixture$timestamp,
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  ),
  glucose_mg_dl = boundary_fixture$glucose_mg_dl,
  stringsAsFactors = FALSE
)) |>
  dplyr::mutate(timestamp = strptime(
    timestamp_text,
    format = "%Y-%m-%dT%H:%M:%SZ",
    unit = "us"
  )) |>
  dplyr::select(patient_id, timestamp, glucose_mg_dl)
anchors <- compute_raw_anchors(boundary_dataset, window_days = 1)
anchor_values <- dplyr::collect(anchors)
arrow_metrics <- compute_patient_metrics_arrow(
  boundary_dataset,
  anchors,
  test_config,
  dataset_label = "boundary_fixture"
)
for (metric_name in metric_column_names()) {
  stopifnot(isTRUE(all.equal(
    as.numeric(arrow_metrics[[metric_name]]),
    as.numeric(data_frame_metrics[[metric_name]]),
    tolerance = 1e-10
  )))
}
stopifnot(
  identical(arrow_metrics$analysis_window_start, anchor_values$window_start),
  identical(arrow_metrics$analysis_window_end, anchor_values$window_end)
)

# The expected-reading count ratio intentionally remains unclipped. A duplicate
# can push it above 100%; this is why it must not be called sensor-active time.
day_timestamps <- seq(
  as.POSIXct("2026-02-01 00:00:00", tz = "UTC"),
  by = "5 min",
  length.out = 288
)
duplicate_fixture <- data.frame(
  patient_id = rep("P_DUPLICATE", 289),
  timestamp = c(day_timestamps, day_timestamps[[1]]),
  glucose_mg_dl = rep(120, 289),
  stringsAsFactors = FALSE
)
duplicate_metrics <- compute_patient_metrics_data_frame(
  duplicate_fixture,
  test_config,
  include_episodes = FALSE
)
stopifnot(
  duplicate_metrics$record_coverage_pct > 100,
  identical(
    clinical_metric_definition(registry, "record_coverage_pct")$
      calculation$clipping,
    "none"
  )
)

# Clinical target comparators are exact. For strict targets, equality is not a
# success; the CV target is explicitly inclusive (<=36%).
tir_target <- clinical_target_definition(registry, "tir_70_180_general")
cv_target <- clinical_target_definition(registry, "cv_general")
tbr_target <- clinical_target_definition(registry, "tbr_70_general")
stopifnot(
  identical(crossing_status_for_target(70, 70.1, tir_target), "improved"),
  identical(crossing_status_for_target(36.1, 36, cv_target), "improved"),
  identical(crossing_status_for_target(4, 3.9, tbr_target), "improved"),
  !target_achieved(70, tir_target$comparator, tir_target$threshold),
  target_achieved(36, cv_target$comparator, cv_target$threshold),
  !target_achieved(4, tbr_target$comparator, tbr_target$threshold)
)

# Deliberate semantic failures must stop rather than silently drift.
unknown_target_error <- tryCatch({
  clinical_target_definition(registry, "invented_target")
  NULL
}, error = identity)
stopifnot(inherits(unknown_target_error, "error"))

misaligned_config <- config
misaligned_config$analysis$ranges$target_upper_inclusive <- 181
range_alignment_error <- tryCatch({
  validate_clinical_metric_alignment(registry, misaligned_config, contract)
  NULL
}, error = identity)
stopifnot(inherits(range_alignment_error, "error"))

unsafe_registry <- registry
unsafe_registry$project_change_thresholds$gmi_absolute_change$universal_mcid <- TRUE
mcid_error <- tryCatch({
  validate_clinical_metric_registry(unsafe_registry)
  NULL
}, error = identity)
stopifnot(inherits(mcid_error, "error"))

unknown_event_registry <- registry
unknown_event_registry$metrics$hypo54_episodes$calculation$event_definition_id <-
  "invented_event_definition"
unknown_event_error <- tryCatch({
  validate_clinical_metric_registry(unknown_event_registry)
  NULL
}, error = identity)
stopifnot(inherits(unknown_event_error, "error"))

event_drift_config <- config
event_drift_config$analysis$episodes$minimum_recovery_duration_minutes <- 10
event_drift_error <- tryCatch({
  validate_clinical_metric_alignment(registry, event_drift_config, contract)
  NULL
}, error = identity)
stopifnot(inherits(event_drift_error, "error"))

event_threshold_registry <- registry
event_threshold_registry$event_definitions[[
  "hypoglycemia_lt54_observed_sequence"
]]$onset$threshold_mg_dl <- 55
event_threshold_error <- tryCatch({
  validate_clinical_metric_alignment(
    event_threshold_registry,
    config,
    contract
  )
  NULL
}, error = identity)
stopifnot(inherits(event_threshold_error, "error"))

# A patient-impact manifest must bind every output to the exact metric registry.
manifest_config <- test_config
manifest_config$outputs$patient_impact_dir <- file.path(
  temporary_root,
  "patient-impact"
)
checklist <- read_quality_checklist(manifest_config)
changes <- make_metric_changes(arrow_metrics, arrow_metrics)
impact <- data.frame(patient_id = "P_BOUNDARY", stringsAsFactors = FALSE)
output_directory <- write_patient_impact_outputs(
  config = manifest_config,
  checklist = checklist,
  raw_metrics = arrow_metrics,
  cleaned_metrics = arrow_metrics,
  metric_changes = changes$long,
  impact = impact,
  metric_summary = data.frame(metric = "mean_glucose"),
  threshold_summary = data.frame(outcome = "none"),
  issue_relationships = NULL
)
manifest <- yaml::read_yaml(file.path(output_directory, "run_manifest.yaml"))
stopifnot(
  identical(manifest$clinical_metric_registry$id, "cgm-clinical-metric-registry"),
  identical(manifest$clinical_metric_registry$version, "0.2.0"),
  identical(
    manifest$clinical_metric_registry$md5,
    unname(tools::md5sum(registry$.registry_path))
  ),
  identical(manifest$primary_metric_estimand_id, "reading_proportion"),
  identical(
    manifest$clinical_population_profile_id,
    "nonpregnant_adults_general"
  )
)

cat("Clinical-metric registry and boundary semantics test passed\n")
