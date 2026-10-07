#!/usr/bin/env Rscript

# ANALYSIS-002: no interpolation across gaps longer than the prespecified
# maximum (15 minutes) or across a sensor/session boundary.
#
# Covers:
#   1. The detector flags a naive grid that interpolates across a 40-minute
#      gap, and accepts interpolation across a 10-minute gap.
#   2. It flags interpolation across a sensor change even when the gap is
#      short, and extrapolation beyond the first or last reading.
#   3. gap_aware_grid() never crosses such a gap: the detector finds nothing
#      in its output, and every raw reading is kept unchanged.
#   4. Raw inputs are not modified.

suppressPackageStartupMessages(library(data.table))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_interpolation_checks.R"))

checklist <- yaml::read_yaml(file.path(analysis_root, "config", "cgm_quality_checklist.yaml"))
rule_by_id <- stats::setNames(checklist$rules, vapply(checklist$rules, `[[`, character(1), "id"))
max_gap <- interpolation_gap_rule(rule_by_id)
stopifnot(max_gap == 15)

t0 <- as.POSIXct("2026-06-01 08:00:00", tz = "UTC")
minutes <- c(0, 5, 10, 15, 20,        # regular
             30,                       # 10-minute gap: may be interpolated
             70, 75, 80,               # 40-minute gap before 70
             90, 95)                   # sensor change between 80 and 90 (10 minutes)
raw <- data.table(
  patient_id = "P",
  timestamp = t0 + 60 * minutes,
  glucose_mg_dl = c(100, 102, 104, 106, 108, 112, 150, 152, 154, 160, 162),
  sensor = c(rep("S1", 9), "S2", "S2")
)
raw_copy <- copy(raw)
grid_times <- t0 + 300 * seq(-1, 20)          # 07:55 to 09:40, every 5 minutes
naive <- data.table(
  patient_id = "P",
  timestamp = grid_times,
  glucose_mg_dl = approx(as.numeric(raw$timestamp), raw$glucose_mg_dl,
                         xout = as.numeric(grid_times), rule = 2)$y
)

cat("Test 1: long gaps are flagged, short gaps are not\n")
flags <- detect_interpolation_across_gaps(raw, naive, max_gap_minutes = max_gap)
long_gap <- flags[grepl("40.0-minute gap", reason)]
stopifnot(
  nrow(long_gap) == 7L,                                  # 08:35 to 09:05
  min(long_gap$timestamp) == t0 + 60 * 35,
  max(long_gap$timestamp) == t0 + 60 * 65,
  !any(flags$timestamp == t0 + 60 * 25)                  # inside the 10-minute gap
)

cat("Test 2: sensor changes and extrapolation are flagged\n")
flags_session <- detect_interpolation_across_gaps(raw, naive, max_gap_minutes = max_gap,
                                                  session_col = "sensor")
stopifnot(
  any(flags_session$timestamp == t0 + 60 * 85 &
        grepl("sensor or session boundary", flags_session$reason)),
  !any(flags$timestamp == t0 + 60 * 85),                 # same gap, no session column
  sum(grepl("extrapolated", flags$reason)) == 2L          # 07:55 and 09:40
)

cat("Test 3: the gap-aware grid never crosses a long gap or a sensor change\n")
grid <- gap_aware_grid(raw, "patient_id", "timestamp", "glucose_mg_dl",
                       interval_minutes = 5, max_gap_minutes = max_gap,
                       session_col = "sensor")
stopifnot(
  !nrow(detect_interpolation_across_gaps(raw, grid, max_gap_minutes = max_gap,
                                         session_col = "sensor")),
  any(grid$timestamp == t0 + 60 * 25 & !grid$observed),  # 10-minute gap filled
  !any(grid$timestamp > t0 + 60 * 30 & grid$timestamp < t0 + 60 * 70),
  !any(grid$timestamp > t0 + 60 * 80 & grid$timestamp < t0 + 60 * 90),
  uniqueN(grid$segment) == 3L
)
observed <- grid[observed == TRUE][order(timestamp)]
stopifnot(
  identical(observed$timestamp, raw$timestamp),
  identical(observed$glucose_mg_dl, raw$glucose_mg_dl)
)

cat("Test 4: inputs are unchanged\n")
stopifnot(identical(raw, raw_copy))

cat("All interpolation-check tests passed.\n")
