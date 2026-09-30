#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))

temporary_root <- tempfile("cgm-profile-audit-")
dir.create(temporary_root, recursive = TRUE)
input_directory <- file.path(temporary_root, "input")
dir.create(input_directory)
input_path <- file.path(input_directory, "deliberate_findings.parquet")

fixture <- data.frame(
  participant = c(
    "P1", "P1", "P1", "P1", "P1", "P1",
    "P2", "P2", "P2", "", "P3"
  ),
  reading_time = c(
    "2026-01-01 00:00:00",
    "2026-01-01 00:05:00",
    "2026-01-01 00:05:00",
    "2026-01-01 00:10:00",
    "2026-01-01 00:10:00",
    "2026-01-01 00:35:00",
    "2026-01-01 00:00:00",
    "2026-01-01 00:05:00",
    "2026-01-01 00:10:00",
    "2026-01-01 00:15:00",
    NA_character_
  ),
  glucose_result = c(
    "100", "110", "110", "120", "130", "Low",
    "500", "High", "not-a-number", "100", "90"
  ),
  stringsAsFactors = FALSE
)
write_parquet(fixture, input_path, compression = "zstd")
input_md5_before <- unname(tools::md5sum(input_path))

dataset_profile <- list(
  project = "deterministic_profile_audit_test",
  input = list(path = input_path, format = "parquet"),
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
  output_directory = file.path(temporary_root, "results"),
  execution = list(max_rows_in_memory = 1000)
)
profile_path <- file.path(temporary_root, "dataset_profile.yaml")
write_yaml(dataset_profile, profile_path)

runner_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(file.path(analysis_root, "scripts", "run_cgm_quality_audit.R"), profile_path)
)
stopifnot(identical(runner_status, 0L))
stopifnot(identical(unname(tools::md5sum(input_path)), input_md5_before))

latest <- read_yaml(file.path(dataset_profile$output_directory, "latest_run.yaml"))
run_directory <- latest$output_directory
expected_outputs <- c(
  "input_file_manifest.csv",
  "dataset_summary.csv",
  "participant_interval_profile.parquet",
  "quality_issues.parquet",
  "quality_summary.csv",
  "unexecuted_rules.csv",
  "scope_limited_rules.csv",
  "quality_report.md",
  "run_manifest.yaml"
)
stopifnot(all(file.exists(file.path(run_directory, expected_outputs))))
input_manifest <- fread(file.path(run_directory, "input_file_manifest.csv"))
stopifnot(nrow(input_manifest) == 1L)
stopifnot(identical(input_manifest$md5, input_md5_before))

summary <- fread(file.path(run_directory, "quality_summary.csv"))
rule_row <- function(target_rule_id) summary[rule_id == target_rule_id]
stopifnot(nrow(summary) == 21L)
stopifnot(rule_row("FILE-001")$result_status == "passed")
stopifnot(rule_row("FILE-001")$execution_coverage == "full")
stopifnot(rule_row("ID-001")$result_status == "failed")
stopifnot(rule_row("ID-001")$execution_coverage == "partial")
stopifnot(rule_row("TIME-001")$result_status == "failed")
stopifnot(rule_row("TIME-002")$result_status == "not_applicable")
stopifnot(rule_row("TIME-003")$result_status == "skipped")
stopifnot(rule_row("DUP-001")$result_status == "failed")
stopifnot(rule_row("DUP-001")$finding_count == 1L)
stopifnot(rule_row("VALUE-001")$result_status == "failed")
stopifnot(rule_row("VALUE-002")$result_status == "failed")
stopifnot(rule_row("VALUE-003")$result_status == "warning")
stopifnot(rule_row("VALUE-004")$result_status == "failed")
stopifnot(rule_row("COMPLETE-001")$result_status == "warning")
stopifnot(rule_row("COMPLETE-002")$result_status == "skipped")
stopifnot(rule_row("ANALYSIS-004")$result_status == "not_applicable")
stopifnot(rule_row("PROV-003")$result_status == "skipped")
stopifnot(rule_row("PRIVACY-001")$result_status == "skipped")

issues <- as.data.table(read_parquet(file.path(run_directory, "quality_issues.parquet")))
required_issue_fields <- c(
  "issue_id", "rule_id", "scope", "action", "action_applied",
  "action_note", "result_status",
  "checklist_version", "processing_run_id", "pipeline_version",
  "detected_utc", "patient_id", "timestamp", "source_record_id",
  "original_value", "corrected_value", "reason", "severity",
  "certainty", "action_family", "affected_record_count"
)
stopifnot(all(required_issue_fields %in% names(issues)))
stopifnot(!anyNA(issues$issue_id))
stopifnot(!anyDuplicated(issues$issue_id))
stopifnot(all(issues$result_status %in% c("failed", "warning")))
stopifnot(!any(issues$action_applied))
stopifnot(all(c(
  "ID-001", "TIME-001", "DUP-001", "VALUE-001", "VALUE-002",
  "VALUE-003", "VALUE-004", "COMPLETE-001", "ANALYSIS-003"
) %in% issues$rule_id))

unexecuted <- fread(file.path(run_directory, "unexecuted_rules.csv"))
stopifnot(all(unexecuted$result_status %in% c("skipped", "not_applicable")))
stopifnot(all(c("TIME-002", "TIME-003", "COMPLETE-002", "ANALYSIS-004") %in%
  unexecuted$rule_id))

scope_limited <- fread(file.path(run_directory, "scope_limited_rules.csv"))
stopifnot(all(c("ID-001", "DUP-001", "VALUE-001") %in% scope_limited$rule_id))

intervals <- as.data.table(read_parquet(file.path(
  run_directory,
  "participant_interval_profile.parquet"
)))
stopifnot(intervals[patient_id == "P1", gaps_over_device_threshold] == 1L)

manifest <- read_yaml(file.path(run_directory, "run_manifest.yaml"))
stopifnot(identical(manifest$mode, "audit_only"))
stopifnot(identical(manifest$raw_input_modified, FALSE))
stopifnot(identical(manifest$status, "review_required_before_analysis"))
stopifnot(manifest$input$rows == nrow(fixture))
stopifnot(identical(manifest$device$profile_id, "dexcom_g6_api_v3_us"))
stopifnot(identical(manifest$versions$audit_runner, "0.2.0"))
stopifnot(nzchar(manifest$checksums$device_profiles_md5))
stopifnot(manifest$execution_coverage_counts$partial >= 1L)

report <- readLines(file.path(run_directory, "quality_report.md"), warn = FALSE)
stopifnot(any(grepl("partial result", report, fixed = TRUE)))
stopifnot(any(grepl("skipped and not-applicable", report, fixed = TRUE)))

# The reference runner must stop above its declared memory limit and must not
# silently substitute a sample.
blocked_profile <- dataset_profile
blocked_profile$project <- "deterministic_memory_block_test"
blocked_profile$output_directory <- file.path(temporary_root, "blocked_results")
blocked_profile$execution$max_rows_in_memory <- 5
blocked_profile_path <- file.path(temporary_root, "blocked_dataset_profile.yaml")
write_yaml(blocked_profile, blocked_profile_path)
blocked_output <- suppressWarnings(system2(
  file.path(R.home("bin"), "Rscript"),
  c(
    file.path(analysis_root, "scripts", "run_cgm_quality_audit.R"),
    blocked_profile_path
  ),
  stdout = TRUE,
  stderr = TRUE
))
blocked_status <- attr(blocked_output, "status")
stopifnot(!is.null(blocked_status), blocked_status != 0L)
blocked_runs <- list.dirs(
  blocked_profile$output_directory,
  recursive = FALSE,
  full.names = TRUE
)
stopifnot(length(blocked_runs) == 1L)
blocked_manifest <- read_yaml(file.path(blocked_runs[[1]], "run_manifest.yaml"))
stopifnot(identical(blocked_manifest$status, "blocked"))
stopifnot(grepl("No sampling was performed", blocked_manifest$reason, fixed = TRUE))
stopifnot(identical(unname(tools::md5sum(input_path)), input_md5_before))

# Any action-applying mode must be refused before processing.
action_profile <- dataset_profile
action_profile$mode <- "apply_approved_deterministic_actions"
action_profile$output_directory <- file.path(temporary_root, "action_results")
action_profile_path <- file.path(temporary_root, "action_dataset_profile.yaml")
write_yaml(action_profile, action_profile_path)
action_output <- suppressWarnings(system2(
  file.path(R.home("bin"), "Rscript"),
  c(
    file.path(analysis_root, "scripts", "run_cgm_quality_audit.R"),
    action_profile_path
  ),
  stdout = TRUE,
  stderr = TRUE
))
action_status <- attr(action_output, "status")
stopifnot(!is.null(action_status), action_status != 0L)
stopifnot(any(grepl("intentionally audit-only", action_output, fixed = TRUE)))
stopifnot(!dir.exists(action_profile$output_directory))

# Missing required columns and malformed Parquet must be blocked and reported.
missing_column_path <- file.path(input_directory, "missing_glucose.parquet")
write_parquet(fixture[, c("participant", "reading_time")], missing_column_path)
missing_column_profile <- dataset_profile
missing_column_profile$project <- "deterministic_missing_column_test"
missing_column_profile$input$path <- missing_column_path
missing_column_profile$output_directory <- file.path(
  temporary_root,
  "missing_column_results"
)
missing_column_profile_path <- file.path(
  temporary_root,
  "missing_column_dataset_profile.yaml"
)
write_yaml(missing_column_profile, missing_column_profile_path)
missing_column_output <- suppressWarnings(system2(
  file.path(R.home("bin"), "Rscript"),
  c(
    file.path(analysis_root, "scripts", "run_cgm_quality_audit.R"),
    missing_column_profile_path
  ),
  stdout = TRUE,
  stderr = TRUE
))
stopifnot(!is.null(attr(missing_column_output, "status")))
missing_column_runs <- list.dirs(
  missing_column_profile$output_directory,
  recursive = FALSE,
  full.names = TRUE
)
stopifnot(length(missing_column_runs) == 1L)
missing_column_manifest <- read_yaml(file.path(
  missing_column_runs[[1]],
  "run_manifest.yaml"
))
stopifnot(identical(missing_column_manifest$status, "blocked"))
stopifnot(identical(missing_column_manifest$rule_id, "FILE-002"))
stopifnot(file.exists(file.path(missing_column_runs[[1]], "schema_errors.csv")))

malformed_path <- file.path(input_directory, "malformed.parquet")
writeLines("This is deliberately not a Parquet file.", malformed_path)
malformed_profile <- dataset_profile
malformed_profile$project <- "deterministic_malformed_parquet_test"
malformed_profile$input$path <- malformed_path
malformed_profile$output_directory <- file.path(temporary_root, "malformed_results")
malformed_profile_path <- file.path(
  temporary_root,
  "malformed_dataset_profile.yaml"
)
write_yaml(malformed_profile, malformed_profile_path)
malformed_output <- suppressWarnings(system2(
  file.path(R.home("bin"), "Rscript"),
  c(
    file.path(analysis_root, "scripts", "run_cgm_quality_audit.R"),
    malformed_profile_path
  ),
  stdout = TRUE,
  stderr = TRUE
))
stopifnot(!is.null(attr(malformed_output, "status")))
malformed_runs <- list.dirs(
  malformed_profile$output_directory,
  recursive = FALSE,
  full.names = TRUE
)
stopifnot(length(malformed_runs) == 1L)
malformed_manifest <- read_yaml(file.path(
  malformed_runs[[1]],
  "run_manifest.yaml"
))
stopifnot(identical(malformed_manifest$status, "blocked"))
stopifnot(identical(malformed_manifest$rule_id, "FILE-001"))
stopifnot(file.exists(file.path(malformed_runs[[1]], "file_errors.csv")))

cat("Dataset-profile audit test passed:", run_directory, "\n")
