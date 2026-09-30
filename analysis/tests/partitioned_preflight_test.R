#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
preflight_script <- file.path(
  analysis_root,
  "scripts",
  "preflight_cgm_quality_audit.R"
)
partitioned_script <- file.path(
  analysis_root,
  "scripts",
  "run_cgm_quality_audit_partitioned.R"
)

temporary_root <- tempfile("cgm-partitioned-preflight-test-")
dir.create(temporary_root, recursive = TRUE)
input_directory <- file.path(temporary_root, "input")
dir.create(input_directory)

file_a <- data.frame(
  participant = c("P1", "P1", "P2", "P2"),
  reading_time = as.POSIXct(
    c(
      "2026-01-01 00:00:00",
      "2026-01-01 00:05:00",
      "2026-01-01 00:00:00",
      "2026-01-01 00:05:00"
    ),
    tz = "UTC"
  ),
  glucose_result = c(100, 105, 110, 115)
)
file_b <- data.frame(
  participant = c("P3", "P3", "P4"),
  reading_time = as.POSIXct(
    c(
      "2026-01-02 00:00:00",
      "2026-01-02 00:05:00",
      "2026-01-02 00:00:00"
    ),
    tz = "UTC"
  ),
  glucose_result = c(120, 125, 130)
)
input_files <- file.path(input_directory, c("part-a.parquet", "part-b.parquet"))
write_parquet(file_a, input_files[[1]], compression = "zstd")
write_parquet(file_b, input_files[[2]], compression = "zstd")
input_checksums <- unname(tools::md5sum(input_files))

base_profile <- list(
  project = "footer_only_preflight_test",
  input = list(path = input_directory, format = "parquet"),
  columns = list(
    patient_id = "participant",
    timestamp = "reading_time",
    glucose = "glucose_result"
  ),
  time = list(
    timezone = "UTC",
    timestamp_semantics = "offset_aware_instant"
  ),
  device = list(profile_id = "dexcom_g6_api_v3_us"),
  glucose_unit = "mg/dL",
  profile = "structural_screen_v1",
  mode = "audit_only",
  execution = list(
    engine = "partitioned_hash",
    batch_size = 3,
    max_rows_per_bucket = 1000,
    input_fingerprint = "md5",
    keep_staging = FALSE,
    protected_output_confirmed = TRUE,
    staging_storage_multiplier = 3,
    output_storage_multiplier = 1
  )
)

run_script <- function(script, profile_path, expected_status = 0L) {
  output <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c(script, profile_path),
    stdout = TRUE,
    stderr = TRUE
  ))
  observed_status <- attr(output, "status")
  if (is.null(observed_status)) observed_status <- 0L
  if (!identical(as.integer(observed_status), as.integer(expected_status))) {
    writeLines(output)
  }
  stopifnot(identical(as.integer(observed_status), as.integer(expected_status)))
  invisible(output)
}

ready_profile <- base_profile
ready_profile$output_directory <- file.path(temporary_root, "ready-output")
ready_profile_path <- file.path(temporary_root, "ready-profile.yaml")
write_yaml(ready_profile, ready_profile_path)
run_script(preflight_script, ready_profile_path)

ready_pointer <- read_yaml(file.path(
  ready_profile$output_directory,
  "latest_preflight.yaml"
))
ready_run <- ready_pointer$output_directory
ready_summary <- read_yaml(file.path(ready_run, "preflight_summary.yaml"))
footer_summary <- read.csv(file.path(
  ready_run,
  "input_file_footer_summary.csv"
))
schema_variants <- read.csv(file.path(ready_run, "schema_variants.csv"))
stopifnot(
  identical(ready_pointer$status, "ready"),
  identical(ready_summary$status, "ready"),
  identical(ready_summary$record_values_read, FALSE),
  identical(ready_summary$participant_identifiers_read, FALSE),
  identical(ready_summary$sampling_used, FALSE),
  ready_summary$input$parquet_file_count == 2,
  ready_summary$input$exact_footer_row_count == nrow(file_a) + nrow(file_b),
  ready_summary$input$schema_variant_count == 1,
  identical(ready_summary$device$profile_id, "dexcom_g6_api_v3_us"),
  identical(
    ready_summary$device$verification_status,
    "authoritative_documented"
  ),
  identical(ready_summary$versions$preflight_runner, "0.2.0"),
  nzchar(ready_summary$checksums$device_profiles_md5),
  ready_summary$execution$selected_hash_buckets == 16,
  identical(ready_summary$storage$gate_passed, TRUE),
  nrow(footer_summary) == 2,
  sum(footer_summary$parquet_rows) == nrow(file_a) + nrow(file_b),
  nrow(schema_variants) == 1,
  file.exists(file.path(ready_run, "preflight_report.md")),
  !file.exists(file.path(ready_run, "quality_issues.parquet")),
  !file.exists(file.path(ready_run, "participant_interval_profile.parquet")),
  !dir.exists(file.path(ready_run, ".sensitive_staging")),
  !dir.exists(file.path(ready_run, "sensitive_staging")),
  identical(unname(tools::md5sum(input_files)), input_checksums)
)

# Unconfirmed protected storage produces a review-required report, and the full
# audit runner refuses to create outputs while the profile explicitly says false.
review_profile <- base_profile
review_profile$output_directory <- file.path(temporary_root, "review-output")
review_profile$execution$protected_output_confirmed <- FALSE
review_profile_path <- file.path(temporary_root, "review-profile.yaml")
write_yaml(review_profile, review_profile_path)
run_script(preflight_script, review_profile_path)
review_run <- read_yaml(file.path(
  review_profile$output_directory,
  "latest_preflight.yaml"
))$output_directory
review_summary <- read_yaml(file.path(review_run, "preflight_summary.yaml"))
stopifnot(
  identical(review_summary$status, "review_required"),
  length(review_summary$review_items) >= 1
)

blocked_full_output <- file.path(temporary_root, "blocked-full-output")
review_profile$output_directory <- blocked_full_output
write_yaml(review_profile, review_profile_path)
run_script(partitioned_script, review_profile_path, expected_status = 1L)
stopifnot(!dir.exists(blocked_full_output))

# A missing required source column is a blocking metadata finding. The report
# is still written, but the preflight returns a nonzero status.
missing_input_directory <- file.path(temporary_root, "missing-column-input")
dir.create(missing_input_directory)
write_parquet(
  file_a[c("participant", "reading_time")],
  file.path(missing_input_directory, "missing-glucose.parquet")
)
missing_profile <- base_profile
missing_profile$input$path <- missing_input_directory
missing_profile$output_directory <- file.path(temporary_root, "missing-output")
missing_profile_path <- file.path(temporary_root, "missing-profile.yaml")
write_yaml(missing_profile, missing_profile_path)
run_script(preflight_script, missing_profile_path, expected_status = 2L)
missing_run <- read_yaml(file.path(
  missing_profile$output_directory,
  "latest_preflight.yaml"
))$output_directory
missing_summary <- read_yaml(file.path(missing_run, "preflight_summary.yaml"))
stopifnot(
  identical(missing_summary$status, "blocked"),
  missing_summary$input$files_missing_required_columns == 1,
  length(missing_summary$blockers) >= 1
)

# Prevent audit or preflight output from being mixed into the immutable input
# collection, including a not-yet-created descendant directory.
nested_profile <- base_profile
nested_profile$output_directory <- file.path(input_directory, "audit-output")
nested_profile_path <- file.path(temporary_root, "nested-profile.yaml")
write_yaml(nested_profile, nested_profile_path)
run_script(preflight_script, nested_profile_path, expected_status = 1L)
run_script(partitioned_script, nested_profile_path, expected_status = 1L)
stopifnot(!dir.exists(nested_profile$output_directory))
stopifnot(identical(unname(tools::md5sum(input_files)), input_checksums))

cat("Partitioned footer-only preflight safety test passed:", ready_run, "\n")
