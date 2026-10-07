#!/usr/bin/env Rscript

# DUP-004: repeated glucose sequence with a fixed time shift.
#
# Covers:
#   1. A day repeated with a 62-minute shift (not one of the listed shifts and
#      not a multiple of the 5-minute cadence) is found, although the copy
#      interleaves with the original readings.
#   2. A long run of High readings (401) is not reported: censored codes
#      repeat whenever glucose stays beyond the device limit.
#   3. A flat stretch is not reported (that is SIGNAL-002).
#   4. A repeated block that contains some High readings is still found.
#   5. The tool-audit fixtures: F15 is found and the other 17 files give no
#      finding.
#   6. Inputs are unchanged.

suppressPackageStartupMessages(library(data.table))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))

checklist <- yaml::read_yaml(file.path(analysis_root, "config", "cgm_quality_checklist.yaml"))
rule <- Filter(function(r) identical(r$id, "DUP-004"), checklist$rules)[[1]]
p <- rule$parameters
detect <- function(d, ...) detect_fixed_shift_sequences(
  d, "patient", "timestamp", "glucose",
  minimum_sequence_length = p$minimum_sequence_length,
  minimum_value_agreement = p$minimum_value_agreement,
  candidate_shift_minutes = unlist(p$candidate_shift_minutes),
  expected_interval_minutes = p$expected_interval_minutes,
  interval_tolerance_seconds = p$interval_tolerance_seconds,
  require_non_overlapping_windows = p$require_non_overlapping_windows,
  search_any_shift = p$search_any_shift,
  censored_values = unlist(p$censored_values_mg_dl),
  maximum_window_repeats = p$maximum_window_repeats,
  minimum_distinct_values = p$minimum_distinct_values,
  any_shift_minimum_sequence_length = p$any_shift_minimum_sequence_length,
  ...
)

t0 <- as.POSIXct("2026-03-01", tz = "UTC")
set.seed(20261006)
n <- 288 * 3
glucose <- round(140 + 50 * sin(seq_len(n) / 25) + cumsum(rnorm(n, 0, 2)))
glucose <- pmin(pmax(glucose, 45), 380)
base <- data.frame(patient = "P", timestamp = t0 + 300 * (seq_len(n) - 1L),
                   glucose = glucose, stringsAsFactors = FALSE)

cat("Test 1: a day repeated with a 62-minute shift is found\n")
day2 <- base[289:576, ]
copy <- transform(day2, timestamp = timestamp + 62 * 60)
shifted <- rbind(base, copy)
shifted_before <- serialize(shifted, NULL)
found <- detect(shifted)
stopifnot(
  nrow(found) == 1L,
  found$estimated_shift_minutes == 62,
  found$maximal_aligned_pair_count == 288L,
  identical(serialize(shifted, NULL), shifted_before)
)
stopifnot(nrow(detect(base)) == 0L)

cat("Test 2: a long run of High readings is not reported\n")
high <- base
high$glucose[c(100:130, 400:430)] <- 401      # two 2.5-hour High stretches
stopifnot(nrow(detect(high)) == 0L)
low <- base
low$glucose[c(100:130, 400:430)] <- 39
stopifnot(nrow(detect(low)) == 0L)

cat("Test 3: a flat stretch is not reported\n")
flat <- base
flat$glucose[200:300] <- 150
stopifnot(nrow(detect(flat)) == 0L)

cat("Test 4: a repeated block with some High readings is still found\n")
with_high <- base
with_high$glucose[300:303] <- 401
day2_high <- with_high[289:576, ]
copy_high <- transform(day2_high, timestamp = timestamp + 62 * 60)
found_high <- detect(rbind(with_high, copy_high))
stopifnot(nrow(found_high) == 1L, found_high$estimated_shift_minutes == 62)

cat("Test 5: tool-audit fixtures\n")
fixture_directory <- file.path(analysis_root, "tool_audit", "fixtures")
read_fixture <- function(file) {
  x <- fread(file.path(fixture_directory, file), colClasses = "character")
  x <- x[`Event Type` == "EGV"]
  token <- tolower(x[["Glucose Value (mg/dL)"]])
  value <- suppressWarnings(as.numeric(ifelse(token == "low", "39",
                                              ifelse(token == "high", "401", token))))
  d <- data.table(
    patient = "A",
    timestamp = as.POSIXct(x[["Timestamp (YYYY-MM-DDThh:mm:ss)"]],
                           format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
    glucose = value
  )[!is.na(timestamp) & !is.na(glucose)]
  as.data.frame(unique(d, by = c("patient", "timestamp")))
}
fixtures <- sort(list.files(fixture_directory, pattern = "^[RF].*\\.csv$"))
stopifnot(length(fixtures) == 18L)
counts <- vapply(fixtures, function(f) nrow(detect(read_fixture(f))), integer(1))
stopifnot(
  counts[["F15_DUP-004_shifted_repeat.csv"]] == 1L,
  all(counts[names(counts) != "F15_DUP-004_shifted_repeat.csv"] == 0L)
)
f15 <- detect(read_fixture("F15_DUP-004_shifted_repeat.csv"))
stopifnot(f15$estimated_shift_minutes == 62, f15$maximal_aligned_pair_count == 288L)

cat("All DUP-004 shift and censoring tests passed.\n")
