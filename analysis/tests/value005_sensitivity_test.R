#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "cgm_patient_sensitivity.R"))

config <- read_analysis_config(file.path(
  analysis_root,
  "config",
  "analysis_config.yaml"
))
config$analysis$window$days <- 1
config$analysis$episodes$enabled_for_large_dataset <- FALSE
parameters <- config$analysis$value005_sensitivity

patient_rows <- function(patient_id, glucose, start = "2026-01-01 00:00:00") {
  data.frame(
    patient = patient_id,
    time = seq(
      as.POSIXct(start, tz = "UTC"),
      by = "5 min",
      length.out = length(glucose)
    ),
    glucose = glucose,
    stringsAsFactors = FALSE
  )
}

fixture <- dplyr::bind_rows(
  patient_rows("P1", c(100, 100, 100, 39, 100, 100, 100)),
  patient_rows("P2", c(NA, NA, NA, 39, NA, NA, NA)),
  patient_rows("P3", c(401, NA, NA, NA, 100)),
  patient_rows("P4", c(100, 100, 100, 401, 401, NA, NA)),
  patient_rows("P5", c(100, NA, NA, 39, NA, NA, NA)),
  data.frame(
    patient = c("P6", "P6"),
    time = as.POSIXct(c(NA, "2026-01-01 00:05:00"), tz = "UTC"),
    glucose = c(39, 100)
  ),
  patient_rows("P7", c(NA, NA, NA, 39, NA, NA, NA, 100)),
  patient_rows("P8", c(10, 500, NA, 401, NA, 10, 500, 120)),
  # Time-window cases (checklist 0.2.10). Only the new rule distinguishes these.
  # P9: six valid neighbors within 15 min, none within 60 mg/dL of the cap -> isolated.
  patient_rows("P9", c(190, 190, 190, 39, 185, 185, 185)),
  # P10: a close reading (70) but 20 minutes away -> outside the window -> isolated.
  data.frame(
    patient = c("P10", "P10"),
    time = as.POSIXct(c("2026-01-02 00:00:00", "2026-01-02 00:20:00"), tz = "UTC"),
    glucose = c(70, 39)
  ),
  # P11: irregular spacing; a 52 twelve minutes later is within the window and
  # within 60 of the cap -> supported.
  data.frame(
    patient = c("P11", "P11"),
    time = as.POSIXct(c("2026-01-03 00:00:00", "2026-01-03 00:12:00"), tz = "UTC"),
    glucose = c(39, 52)
  )
)
fixture_before <- serialize(fixture, NULL)

context <- profile_boundary_value_context(
  fixture,
  "patient",
  "time",
  "glucose",
  parameters
)
isolated <- detect_isolated_boundary_values(
  fixture,
  "patient",
  "time",
  "glucose",
  parameters
)
stopifnot(
  identical(parameters$neighbor_definition, "time_window"),
  identical(serialize(fixture, NULL), fixture_before),
  nrow(context) == 12L,
  sum(context$assessment_status == "assessed") == 11L,
  sum(context$assessment_status != "assessed") == 1L,
  nrow(isolated) == 6L,
  identical(sort(isolated$patient_id), c("P10", "P2", "P3", "P7", "P8", "P9")),
  all(isolated$supporting_neighbor_count == 0L),
  context$valid_neighbor_count[context$patient_id == "P9"] == 6L,
  context$is_isolated[context$patient_id == "P11"] == FALSE,
  all(context$neighbor_definition == "time_window")
)
stopifnot(
  context$is_isolated[context$patient_id == "P1"] == FALSE,
  all(context$is_isolated[context$patient_id == "P4"] == FALSE),
  context$is_isolated[context$patient_id == "P5"] == FALSE,
  is.na(context$is_isolated[context$patient_id == "P6"])
)

result <- run_value005_sensitivity_data_frame(
  fixture,
  config,
  patient_col = "patient",
  timestamp_col = "time",
  glucose_col = "glucose"
)
stopifnot(
  identical(serialize(fixture, NULL), fixture_before),
  result$prevalence$boundary_candidates == 12L,
  result$prevalence$assessed_boundary_candidates == 11L,
  result$prevalence$isolated_boundary_candidates == 6L,
  result$prevalence$affected_participants == 6L,
  result$prevalence$low_isolated_candidates == 4L,
  result$prevalence$high_isolated_candidates == 2L
)
p2 <- result$policy_impact[result$policy_impact$patient_id == "P2", ]
p7 <- result$policy_impact[result$policy_impact$patient_id == "P7", ]
p8 <- result$policy_impact[result$policy_impact$patient_id == "P8", ]
stopifnot(
  isTRUE(p2$sensitivity_no_numeric_observations),
  isTRUE(all.equal(p7$delta_tbr70_pp, -50)),
  isTRUE(all.equal(p7$delta_mean_glucose_mg_dl, 30.5)),
  isTRUE(all.equal(p8$delta_tar180_pp, -50))
)
stopifnot(
  !any(c("action_applied", "selected_true_value") %in%
    names(result$isolated_findings)),
  all(c(
    "primary_policy",
    "sensitivity_policy",
    "delta_sensitivity_minus_primary",
    "sensitivity_missing"
  ) %in% names(result$metric_changes))
)

row_parameters <- parameters
row_parameters$neighbor_definition <- "row_count"
row_isolated <- detect_isolated_boundary_values(
  fixture,
  "patient",
  "time",
  "glucose",
  row_parameters
)
stopifnot(
  identical(sort(row_isolated$patient_id), c("P2", "P3", "P7", "P8")),
  all(row_isolated$neighbor_definition == "row_count")
)

duplicate_fixture <- data.frame(
  patient = c("D1", "D1"),
  time = as.POSIXct(rep("2026-01-01 00:00:00", 2), tz = "UTC"),
  glucose = c(39, 100)
)
duplicate_error <- tryCatch(
  profile_boundary_value_context(
    duplicate_fixture,
    "patient",
    "time",
    "glucose",
    parameters
  ),
  error = identity
)
stopifnot(inherits(duplicate_error, "error"))

cat("VALUE-005 sensitivity tests passed\n")
