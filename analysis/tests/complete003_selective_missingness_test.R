#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "cgm_selective_missingness.R"))

config <- read_analysis_config(file.path(
  analysis_root,
  "config",
  "analysis_config.yaml"
))
config$analysis$complete003_selective_missingness$minimum_stratum_transitions <- 1

patient_rows <- function(
    patient,
    times,
    glucose,
    device,
    censor = rep("none", length(glucose)),
    source_timezone = "pst") {
  data.frame(
    patient = patient,
    time = as.POSIXct(paste("2026-01-01", times), tz = "UTC"),
    glucose = glucose,
    device = device,
    censor = censor,
    source_timezone = source_timezone,
    stringsAsFactors = FALSE
  )
}

fixture <- dplyr::bind_rows(
  patient_rows(
    "P1",
    c("00:00:00", "00:05:00", "00:15:00", "00:20:00"),
    c(100, 39, 120, 130),
    "A",
    c("none", "low", "none", "none")
  ),
  patient_rows(
    "P2",
    c("00:55:00", "01:00:00", "01:15:00"),
    c(100, 60, 80),
    "B"
  ),
  patient_rows(
    "P3",
    c("02:00:00", "02:05:00", "02:10:00"),
    c(220, 215, 210),
    "A"
  ),
  data.frame(
    patient = "P4",
    time = as.POSIXct(NA, tz = "UTC"),
    glucose = 100,
    device = "A",
    censor = "none",
    source_timezone = "pst"
  )
)
fixture_before <- serialize(fixture, NULL)

result <- run_complete003_selective_missingness_data_frame(
  fixture,
  config,
  patient_col = "patient",
  timestamp_col = "time",
  glucose_col = "glucose",
  device_col = "device",
  glucose_state_col = "censor",
  source_timezone_col = "source_timezone"
)
stopifnot(
  identical(serialize(fixture, NULL), fixture_before),
  result$input_coverage$input_records == 11L,
  result$input_coverage$usable_records == 10L,
  result$input_coverage$eligible_transitions == 7L,
  sum(result$transitions$gap_onset) == 2L,
  sum(result$transitions$missing_expected_slots) == 3L,
  !any(result$transitions$source_row_index == 4L),
  identical(unique(result$estimand$terminal_interval_policy),
    "exclude_right_censored"),
  isTRUE(result$input_coverage$glucose_state_available),
  isTRUE(result$input_coverage$source_timezone_available)
)

glucose_risk <- result$stratified_gap_rates |>
  dplyr::filter(.data$variable == "preceding_glucose_range")
low <- glucose_risk[glucose_risk$level == "low_54_to_lt70", ]
high <- glucose_risk[glucose_risk$level == "high_gt180_to_250", ]
stopifnot(
  isTRUE(all.equal(low$gap_onset_risk_pct, 100)),
  isTRUE(all.equal(high$gap_onset_risk_pct, 0)),
  isTRUE(low$diagnostic_signal),
  isTRUE(high$diagnostic_signal)
)

p2_gap <- result$transitions |>
  dplyr::filter(.data$patient_id == "P2", .data$gap_onset)
stopifnot(
  nrow(p2_gap) == 1L,
  p2_gap$preceding_glucose_range == "low_54_to_lt70",
  p2_gap$preceding_rate_band == "rapid_fall",
  p2_gap$missing_expected_slots == 2L,
  p2_gap$hour_utc == 1L
)
p1_gap <- result$transitions |>
  dplyr::filter(.data$patient_id == "P1", .data$gap_onset)
stopifnot(
  nrow(p1_gap) == 1L,
  p1_gap$preceding_censor_state == "low",
  p1_gap$preceding_value_semantics == "low_censored_boundary",
  p1_gap$source_timezone_label == "pst"
)
semantic_risk <- result$stratified_gap_rates |>
  dplyr::filter(
    .data$variable == "preceding_value_semantics",
    .data$level == "low_censored_boundary"
  )
stopifnot(
  nrow(semantic_risk) == 1L,
  semantic_risk$eligible_transitions == 1L,
  semantic_risk$gap_onsets == 1L,
  isTRUE(semantic_risk$diagnostic_signal)
)
stopifnot(all(c(
  "patient_id", "variable", "level", "eligible_transitions",
  "gap_onsets", "gap_onset_risk_pct"
) %in% names(result$participant_stratum_risk)))

collision_fixture <- patient_rows(
  "D1",
  c("00:00:00", "00:04:00", "00:10:00"),
  c(100, 101, 102),
  "A"
)
collision_error <- tryCatch(
  build_complete003_gap_transitions(
    collision_fixture,
    config,
    "patient",
    "time",
    "glucose",
    "device"
  ),
  error = identity
)
stopifnot(inherits(collision_error, "error"))

summary_only <- run_complete003_selective_missingness_data_frame(
  fixture,
  config,
  patient_col = "patient",
  timestamp_col = "time",
  glucose_col = "glucose",
  device_col = "device",
  glucose_state_col = "censor",
  source_timezone_col = "source_timezone",
  retain_transitions = FALSE
)
stopifnot(
  is.null(summary_only$transitions),
  nrow(summary_only$participant_summary) == 3L,
  sum(summary_only$participant_summary$gap_onsets) == 2L
)

cat("COMPLETE-003 selective-missingness tests passed\n")
