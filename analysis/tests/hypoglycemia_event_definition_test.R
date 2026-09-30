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
contract <- read_data_contract(config)
registry <- clinical_metric_registry(config)
stopifnot(isTRUE(validate_clinical_metric_alignment(registry, config, contract)))

definition_for_metric <- function(metric_id) {
  clinical_event_definition(
    registry,
    clinical_metric_definition(
      registry,
      metric_id
    )$calculation$event_definition_id
  )
}
hypo70 <- definition_for_metric("hypo70_episodes")
hypo54 <- definition_for_metric("hypo54_episodes")
episode_config <- config$analysis$episodes

times <- function(n, start = "2026-01-01 00:00:00", by = "5 min") {
  seq(as.POSIXct(start, tz = "UTC"), by = by, length.out = n)
}

# The declared support convention gives a regular five-minute sequence no more
# than one expected interval per reading. Therefore three regular low readings
# supply 15 minutes of onset support; two readings do not.
exact_support <- detect_governed_hypoglycemia_events(
  times(6),
  c(65, 64, 63, 75, 76, 77),
  hypo70,
  episode_config
)
stopifnot(
  nrow(exact_support) == 1L,
  exact_support$onset_support_minutes == 15,
  isTRUE(all.equal(exact_support$onset_confirmed_at, times(6)[[3]])),
  isTRUE(all.equal(exact_support$event_end, times(6)[[4]])),
  isTRUE(all.equal(exact_support$recovery_confirmed_at, times(6)[[6]])),
  isTRUE(exact_support$left_censored),
  !exact_support$right_censored,
  identical(exact_support$left_censor_reason, "analysis_start")
)
too_short <- detect_governed_hypoglycemia_events(
  times(5),
  c(65, 64, 75, 76, 77),
  hypo70,
  episode_config
)
stopifnot(nrow(too_short) == 0L)

# Closely spaced observations cannot acquire 15 minutes of support merely by
# contributing three rows.
crowded_times <- as.POSIXct(c(
  "2026-01-01 00:00:00",
  "2026-01-01 00:01:00",
  "2026-01-01 00:02:00",
  "2026-01-01 00:07:00",
  "2026-01-01 00:12:00"
), tz = "UTC")
crowded <- detect_governed_hypoglycemia_events(
  crowded_times,
  c(65, 64, 63, 75, 76),
  hypo70,
  episode_config
)
stopifnot(nrow(crowded) == 0L)

# A recovery shorter than 15 minutes does not end the event. A second low run
# before confirmed recovery remains part of the same event.
interrupted_recovery <- detect_governed_hypoglycemia_events(
  times(11),
  c(100, 65, 64, 63, 75, 76, 62, 61, 60, 75, 76),
  hypo70,
  episode_config
)
stopifnot(
  nrow(interrupted_recovery) == 1L,
  !interrupted_recovery$left_censored,
  isTRUE(interrupted_recovery$right_censored),
  identical(interrupted_recovery$right_censor_reason, "analysis_end")
)

# Three recovery readings make the participant eligible for a second event.
two_events <- detect_governed_hypoglycemia_events(
  times(13),
  c(100, 65, 64, 63, 75, 76, 77, 65, 64, 63, 75, 76, 77),
  hypo70,
  episode_config
)
stopifnot(
  nrow(two_events) == 2L,
  all(!two_events$left_censored),
  all(!two_events$right_censored)
)

# An observed non-low reading interrupts onset qualification; the old
# sub-threshold-only implementation could silently discard such a reading.
interrupted_onset <- detect_governed_hypoglycemia_events(
  times(6),
  c(65, 75, 65, 64, 75, 76),
  hypo70,
  episode_config
)
stopifnot(nrow(interrupted_onset) == 0L)

# A gap above the governed maximum is never interpolated. It right-censors the
# open event and marks a qualifying sequence at the next segment boundary as
# left-censored rather than asserting physiologic continuity.
gap_times <- as.POSIXct(c(
  "2026-01-01 00:00:00", "2026-01-01 00:05:00",
  "2026-01-01 00:10:00", "2026-01-01 00:30:00",
  "2026-01-01 00:35:00", "2026-01-01 00:40:00",
  "2026-01-01 00:45:00", "2026-01-01 00:50:00",
  "2026-01-01 00:55:00"
), tz = "UTC")
gap_events <- detect_governed_hypoglycemia_events(
  gap_times,
  c(65, 64, 63, 65, 64, 63, 75, 76, 77),
  hypo70,
  episode_config
)
stopifnot(
  nrow(gap_events) == 2L,
  gap_events$right_censored[[1]],
  identical(gap_events$right_censor_reason[[1]], "gap"),
  gap_events$left_censored[[2]],
  identical(gap_events$left_censor_reason[[2]], "gap"),
  !gap_events$right_censored[[2]]
)

# Clinically significant below-54 events use the same >=70 recovery threshold
# and remain nested within the corresponding below-70 event count.
nested_glucose <- c(100, 65, 53, 52, 51, 60, 62, 65, 75, 76, 77)
nested_times <- times(length(nested_glucose))
below70_events <- detect_governed_hypoglycemia_events(
  nested_times,
  nested_glucose,
  hypo70,
  episode_config
)
below54_events <- detect_governed_hypoglycemia_events(
  nested_times,
  nested_glucose,
  hypo54,
  episode_config
)
stopifnot(
  nrow(below70_events) == 1L,
  nrow(below54_events) == 1L,
  identical(below54_events$recovery_threshold_mg_dl, 70)
)

# Duplicate timestamps make event ordering ambiguous and must stop.
duplicate_error <- tryCatch({
  detect_governed_hypoglycemia_events(
    as.POSIXct(c(
      "2026-01-01 00:00:00",
      "2026-01-01 00:00:00",
      "2026-01-01 00:05:00"
    ), tz = "UTC"),
    c(65, 64, 63),
    hypo70,
    episode_config
  )
  NULL
}, error = identity)
stopifnot(inherits(duplicate_error, "error"))

# The optional in-memory patient summary is wired to the governed definitions;
# the primary large-dataset contract remains episode-free until a separate
# the large-dataset event layer is governed and validated separately.
patient_fixture <- data.frame(
  patient_id = rep("P_EVENT", length(nested_glucose)),
  timestamp = nested_times,
  glucose_mg_dl = nested_glucose,
  stringsAsFactors = FALSE
)
patient_metrics <- compute_patient_metrics_data_frame(
  patient_fixture,
  config,
  include_episodes = TRUE,
  dataset_label = "event_fixture"
)
stopifnot(
  patient_metrics$hypo70_episodes == 1L,
  patient_metrics$hypo54_episodes == 1L,
  identical(patient_metrics$metric_configuration_version, "0.2.0")
)

cat("Governed hypoglycemia-event definition test passed\n")
