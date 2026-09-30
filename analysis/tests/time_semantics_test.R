#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "cgm_time_semantics.R"))

fixture <- data.frame(
  patient = c(
    rep("P1", 4),
    rep("P2", 3),
    rep("P3", 3),
    rep("P4", 3)
  ),
  time = as.POSIXct(c(
    "2025-03-09 09:00:00", "2025-03-09 09:55:00",
    "2025-03-09 09:00:00", "2025-03-09 09:05:00",
    "2025-03-10 00:00:00", "2025-03-10 00:05:00",
    "2025-03-10 00:10:00",
    "2025-04-01 09:00:00", "2025-04-01 09:55:00",
    "2025-04-01 09:00:00",
    "2025-11-02 08:00:00", "2025-11-02 08:55:00",
    "2025-11-02 10:00:00"
  ), tz = "UTC"),
  source_order = c(1:4, 1:3, 1:3, 1:3),
  glucose = c(
    100, 105, 110, 115,
    100, 101, 102,
    90, 91, 92,
    120, 121, 122
  ),
  transmitter_time = c(100, 3400, 3700, 4000, 100, 400, 700,
                       100, 3400, 3700, 100, 3400, 3700),
  transmitter = c(
    rep("T1", 4), rep("T2", 3), rep("T3", 3), rep("T4", 3)
  ),
  timezone = c(
    rep("pst", 4), rep("cst", 3), rep("pst", 3), rep("cst", 3)
  ),
  stream = c(
    rep("S1", 4), rep("S2", 3), rep("S3", 3), rep("S4", 3)
  ),
  stringsAsFactors = FALSE
)
fixture_before <- serialize(fixture, NULL)

result <- audit_cgm_time_semantics_data_frame(
  fixture,
  patient_col = "patient",
  timestamp_col = "time",
  source_order_col = "source_order",
  glucose_col = "glucose",
  transmitter_time_col = "transmitter_time",
  transmitter_id_col = "transmitter",
  source_timezone_col = "timezone",
  stream_col = "stream"
)

summary <- result$dataset_summary
stopifnot(
  identical(serialize(fixture, NULL), fixture_before),
  summary$input_records == 13L,
  summary$ordered_transitions == 9L,
  summary$timestamp_reversals == 2L,
  summary$reverse_with_forward_transmitter == 2L,
  summary$one_hour_clock_discrepancies == 3L,
  summary$spring_dst_associated_signatures == 1L,
  summary$fall_dst_associated_signatures == 1L,
  summary$dst_associated_signatures == 2L,
  summary$tied_timestamp_groups == 2L,
  summary$different_value_ties == 2L,
  summary$affected_participants == 3L,
  nrow(result$flagged_transitions) == 3L,
  identical(unique(result$estimand$modifies), "none")
)

p1 <- result$participant_summary[
  result$participant_summary$patient_id == "P1",
]
p3 <- result$participant_summary[
  result$participant_summary$patient_id == "P3",
]
p4 <- result$participant_summary[
  result$participant_summary$patient_id == "P4",
]
stopifnot(
  p1$dst_associated_signatures == 1L,
  p3$dst_associated_signatures == 0L,
  p3$one_hour_clock_discrepancies == 1L,
  p4$fall_dst_associated_signatures == 1L
)

duplicate_order <- fixture
duplicate_order$source_order[4] <- 3
duplicate_error <- tryCatch(
  audit_cgm_time_semantics_data_frame(
    duplicate_order,
    patient_col = "patient",
    timestamp_col = "time",
    source_order_col = "source_order"
  ),
  error = identity
)
stopifnot(inherits(duplicate_error, "error"))

cat("CGM time-semantics tests passed\n")
