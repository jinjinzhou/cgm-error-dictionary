#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))

contract <- list(
  interval_minutes = 5,
  origin_utc = "1970-01-01T00:00:00Z",
  closure = "left_closed_right_open",
  timezone = "UTC",
  rounding = "floor"
)
validate_binning_contract(contract)

boundary_times <- as.POSIXct(
  c(
    "2026-01-01 00:00:00",
    "2026-01-01 00:04:59",
    "2026-01-01 00:05:00",
    "2025-12-31 23:59:59"
  ),
  tz = "UTC"
)
expected_bins <- as.POSIXct(
  c(
    "2026-01-01 00:00:00",
    "2026-01-01 00:00:00",
    "2026-01-01 00:05:00",
    "2025-12-31 23:55:00"
  ),
  tz = "UTC"
)
stopifnot(identical(canonical_bin_start(boundary_times, contract), expected_bins))

stage_contracts <- list(
  ingestion = contract,
  quality_checks = contract,
  metric_derivation = contract
)
stopifnot(nrow(binning_contract_mismatches(stage_contracts)) == 0L)
stopifnot(isTRUE(assert_consistent_binning_contracts(stage_contracts)))
changed_origin <- contract
changed_origin$origin_utc <- "1970-01-01T00:02:30Z"
origin_mismatch <- binning_contract_mismatches(list(
  ingestion = contract,
  metric_derivation = changed_origin
))
stopifnot(
  nrow(origin_mismatch) == 1L,
  identical(origin_mismatch$field, "origin_utc")
)
origin_error <- tryCatch(
  assert_consistent_binning_contracts(list(
    ingestion = contract,
    metric_derivation = changed_origin
  )),
  error = identity
)
stopifnot(inherits(origin_error, "error"))

changed_closure <- contract
changed_closure$closure <- "right_closed_left_open"
closure_error <- tryCatch(
  assert_consistent_binning_contracts(list(
    ingestion = contract,
    metric_derivation = changed_closure
  )),
  error = identity
)
stopifnot(inherits(closure_error, "error"))

changed_timezone <- contract
changed_timezone$timezone <- "America/Los_Angeles"
timezone_error <- tryCatch(
  assert_consistent_binning_contracts(list(
    ingestion = contract,
    metric_derivation = changed_timezone
  )),
  error = identity
)
stopifnot(inherits(timezone_error, "error"))

dual_clock_fixture <- data.frame(
  patient = c("P1", "P1", "P2", "P2", "P3", "P3", "P4"),
  display_time = as.POSIXct(
    c(
      "2026-01-01 00:01:00", "2026-01-01 00:02:00",
      "2026-01-01 01:01:00", "2026-01-01 01:06:00",
      "2026-01-01 02:01:00", "2026-01-01 02:06:00",
      NA
    ),
    tz = "UTC"
  ),
  system_time = as.POSIXct(
    c(
      "2026-01-01 00:01:00", "2026-01-01 00:06:00",
      "2026-01-01 01:02:00", "2026-01-01 01:03:00",
      "2026-01-01 02:01:00", "2026-01-01 02:06:00",
      "2026-01-01 03:00:00"
    ),
    tz = "UTC"
  ),
  glucose = c(100, 101, 110, 111, 120, 121, 130),
  stringsAsFactors = FALSE
)
fixture_before <- serialize(dual_clock_fixture, NULL)
dual_conflicts <- detect_dual_clock_bin_conflicts(
  dual_clock_fixture,
  patient_col = "patient",
  display_col = "display_time",
  system_col = "system_time",
  contract = contract
)
stopifnot(
  identical(serialize(dual_clock_fixture, NULL), fixture_before),
  nrow(dual_conflicts) == 2L,
  identical(dual_conflicts$rule_id, c("DUP-002", "DUP-003")),
  identical(dual_conflicts$patient_id, c("P1", "P2")),
  all(dual_conflicts$distinct_mapped_bins == 2L),
  all(dual_conflicts$affected_record_count == 2L),
  all(dual_conflicts$mapped_time_span_seconds == 300)
)
stopifnot(!any(c("selected", "excluded", "cleaned") %in% names(dual_conflicts)))

bin_fixture <- data.frame(
  patient = c("P1", "P1", "P1", "P2", "P2", "P3"),
  standardized_time = as.POSIXct(
    c(
      "2026-01-01 00:00:10", "2026-01-01 00:04:50",
      "2026-01-01 00:05:00", "2026-01-01 01:00:00",
      "2026-01-01 01:05:00", NA
    ),
    tz = "UTC"
  ),
  glucose = c(100, 112, 120, 130, 140, 150),
  stringsAsFactors = FALSE
)
bin_fixture_before <- serialize(bin_fixture, NULL)
unresolved <- detect_unresolved_bin_observations(
  bin_fixture,
  patient_col = "patient",
  standardized_timestamp_col = "standardized_time",
  contract = contract,
  glucose_col = "glucose"
)
stopifnot(
  identical(serialize(bin_fixture, NULL), bin_fixture_before),
  nrow(unresolved) == 1L,
  identical(unresolved$rule_id, "BIN-001"),
  identical(unresolved$patient_id, "P1"),
  unresolved$affected_record_count == 2L,
  unresolved$within_bin_glucose_range == 12
)
stopifnot(!any(c("selected", "excluded", "cleaned") %in% names(unresolved)))

missing_column_error <- tryCatch(
  detect_dual_clock_bin_conflicts(
    dual_clock_fixture,
    "patient",
    "display_time",
    "missing_system_time",
    contract
  ),
  error = identity
)
stopifnot(inherits(missing_column_error, "error"))

sequence_values <- c(
  101, 117, 109, 134, 128, 151,
  143, 166, 158, 181, 174, 196
)
sequence_fixture <- rbind(
  data.frame(
    patient = "P_SHIFT",
    timestamp = as.POSIXct("2026-01-02 00:00:00", tz = "UTC") +
      seq(0, by = 300, length.out = 24),
    glucose = c(sequence_values, sequence_values),
    stringsAsFactors = FALSE
  ),
  data.frame(
    patient = "P_NEGATIVE",
    timestamp = as.POSIXct("2026-01-03 00:00:00", tz = "UTC") +
      seq(0, by = 300, length.out = 24),
    glucose = c(sequence_values, sequence_values + 1),
    stringsAsFactors = FALSE
  ),
  data.frame(
    patient = "P_SHORT",
    timestamp = as.POSIXct("2026-01-04 00:00:00", tz = "UTC") +
      seq(0, by = 300, length.out = 24),
    glucose = c(sequence_values, c(sequence_values[1:11], 197)),
    stringsAsFactors = FALSE
  ),
  data.frame(
    patient = c(NA, ""),
    timestamp = as.POSIXct(c(NA, "2026-01-05 00:00:00"), tz = "UTC"),
    glucose = c(NA, 120),
    stringsAsFactors = FALSE
  )
)
sequence_before <- serialize(sequence_fixture, NULL)
shift_findings <- detect_fixed_shift_sequences(
  sequence_fixture,
  patient_col = "patient",
  timestamp_col = "timestamp",
  glucose_col = "glucose",
  minimum_sequence_length = 12,
  minimum_value_agreement = 0.95,
  candidate_shift_minutes = c(60, 300, 1440),
  expected_interval_minutes = 5,
  interval_tolerance_seconds = 1,
  require_non_overlapping_windows = TRUE
)
stopifnot(
  identical(serialize(sequence_fixture, NULL), sequence_before),
  nrow(shift_findings) == 1L,
  identical(shift_findings$rule_id, "DUP-004"),
  identical(shift_findings$patient_id, "P_SHIFT"),
  shift_findings$estimated_shift_minutes == 60,
  shift_findings$aligned_pair_count == 12L,
  shift_findings$maximal_aligned_pair_count == 12L,
  shift_findings$value_match_count == 12L,
  shift_findings$agreement == 1,
  shift_findings$expected_interval_minutes == 5,
  !shift_findings$windows_overlap,
  shift_findings$reference_end < shift_findings$candidate_start,
  shift_findings$maximal_reference_start == shift_findings$reference_start,
  shift_findings$maximal_reference_end == shift_findings$reference_end,
  shift_findings$maximal_candidate_start == shift_findings$candidate_start,
  shift_findings$maximal_candidate_end == shift_findings$candidate_end,
  as.numeric(difftime(
    shift_findings$candidate_start,
    shift_findings$reference_start,
    units = "mins"
  )) == 60
)
stopifnot(!any(c("selected", "excluded", "cleaned") %in% names(shift_findings)))

unsupported_approximate_agreement <- tryCatch(
  detect_fixed_shift_sequences(
    sequence_fixture,
    "patient",
    "timestamp",
    "glucose",
    minimum_sequence_length = 20,
    minimum_value_agreement = 0.95,
    candidate_shift_minutes = 60
  ),
  error = identity
)
stopifnot(inherits(unsupported_approximate_agreement, "error"))

overlapping_shift_error <- tryCatch(
  detect_fixed_shift_sequences(
    sequence_fixture,
    "patient",
    "timestamp",
    "glucose",
    minimum_sequence_length = 12,
    candidate_shift_minutes = 5
  ),
  error = identity
)
stopifnot(inherits(overlapping_shift_error, "error"))

irregular_reference_time <- as.POSIXct("2026-01-06 00:00:00", tz = "UTC") +
  c(seq(0, by = 300, length.out = 6), seq(2100, by = 300, length.out = 6))
irregular_sequence_fixture <- data.frame(
  patient = "P_IRREGULAR",
  timestamp = c(irregular_reference_time, irregular_reference_time + 7200),
  glucose = rep(sequence_values, 2),
  stringsAsFactors = FALSE
)
irregular_findings <- detect_fixed_shift_sequences(
  irregular_sequence_fixture,
  "patient",
  "timestamp",
  "glucose",
  candidate_shift_minutes = 120
)
stopifnot(nrow(irregular_findings) == 0L)

duplicate_timestamp_fixture <- rbind(
  sequence_fixture,
  sequence_fixture[1, , drop = FALSE]
)
duplicate_timestamp_error <- tryCatch(
  detect_fixed_shift_sequences(
    duplicate_timestamp_fixture,
    "patient",
    "timestamp",
    "glucose"
  ),
  error = identity
)
stopifnot(inherits(duplicate_timestamp_error, "error"))

missing_sequence_column_error <- tryCatch(
  detect_fixed_shift_sequences(
    sequence_fixture,
    "patient",
    "timestamp",
    "missing_glucose"
  ),
  error = identity
)
stopifnot(inherits(missing_sequence_column_error, "error"))

cat("Priority rule handler tests passed\n")
