#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(
  analysis_root,
  "R",
  "cgm_hypoglycemia_event_analysis.R"
))

config <- read_analysis_config(file.path(
  analysis_root,
  "config",
  "analysis_config.yaml"
))
config$analysis$episodes$enabled_for_large_dataset <- TRUE

times <- function(n, start) {
  seq(as.POSIXct(start, tz = "UTC"), by = "5 min", length.out = n)
}
fixture <- dplyr::bind_rows(
  data.frame(
    patient_id = "patient_nested",
    timestamp = times(10, "2026-01-01 00:00:00"),
    glucose_mg_dl = c(100, 65, 53, 52, 51, 60, 65, 75, 76, 77)
  ),
  data.frame(
    patient_id = "patient_boundary",
    timestamp = times(6, "2026-01-02 00:00:00"),
    glucose_mg_dl = c(65, 64, 63, 75, 76, 77)
  ),
  data.frame(
    patient_id = "patient_none",
    timestamp = times(6, "2026-01-03 00:00:00"),
    glucose_mg_dl = c(100, 110, 120, 130, 140, 150)
  ),
  data.frame(
    patient_id = "patient_definition_specific_censor",
    timestamp = times(9, "2026-01-04 00:00:00"),
    glucose_mg_dl = c(65, 64, 63, 53, 52, 51, 75, 76, 77)
  )
)

result <- run_governed_hypoglycemia_events_data_frame(
  fixture,
  config,
  data_version = "fixture_primary",
  processing_partition = "fixture-part"
)
stopifnot(
  nrow(result$patient_summary) == 8L,
  nrow(result$event_details) == 5L,
  all(result$checks),
  all(result$patient_summary$processing_partition == "fixture-part"),
  all(result$event_details$data_version == "fixture_primary")
)

nested_summary <- result$patient_summary[
  result$patient_summary$patient_id == "patient_nested",
  ,
  drop = FALSE
]
stopifnot(
  all(nested_summary$event_count_primary == 1L),
  all(nested_summary$event_count_uncensored == 1L),
  all(nested_summary$event_count_any_censored == 0L)
)

boundary_summary <- result$patient_summary[
  result$patient_summary$patient_id == "patient_boundary",
  ,
  drop = FALSE
]
stopifnot(
  boundary_summary$event_count_primary[
    boundary_summary$event_definition_id ==
      "hypoglycemia_lt70_observed_sequence"
  ] == 1L,
  boundary_summary$event_count_uncensored[
    boundary_summary$event_definition_id ==
      "hypoglycemia_lt70_observed_sequence"
  ] == 0L,
  boundary_summary$event_count_left_censored[
    boundary_summary$event_definition_id ==
      "hypoglycemia_lt70_observed_sequence"
  ] == 1L
)

none_summary <- result$patient_summary[
  result$patient_summary$patient_id == "patient_none",
  ,
  drop = FALSE
]
stopifnot(
  all(none_summary$event_count_primary == 0L),
  all(!none_summary$participant_has_primary_event)
)

# Censoring is definition-specific. A below-70 event may begin at the analysis
# boundary while its nested below-54 sequence begins later. The primary counts
# remain nested, but excluding censored events separately can leave one
# uncensored below-54 event and zero uncensored below-70 events.
definition_specific <- result$patient_summary[
  result$patient_summary$patient_id ==
    "patient_definition_specific_censor",
  ,
  drop = FALSE
]
stopifnot(
  all(definition_specific$event_count_primary == 1L),
  definition_specific$event_count_uncensored[
    definition_specific$event_definition_id ==
      "hypoglycemia_lt70_observed_sequence"
  ] == 0L,
  definition_specific$event_count_uncensored[
    definition_specific$event_definition_id ==
      "hypoglycemia_lt54_observed_sequence"
  ] == 1L
)

duplicate_fixture <- rbind(fixture, fixture[1, , drop = FALSE])
duplicate_error <- tryCatch(
  {
    run_governed_hypoglycemia_events_data_frame(
      duplicate_fixture,
      config,
      data_version = "duplicate_fixture"
    )
    NULL
  },
  error = function(condition) condition
)
stopifnot(
  inherits(duplicate_error, "error"),
  grepl("duplicate patient timestamps", conditionMessage(duplicate_error))
)

cat("Hypoglycemia event analysis test passed.\n")
