#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
temporary_root <- tempfile("cgm-partitioned-audit-test-")
dir.create(temporary_root, recursive = TRUE)
input_directory <- file.path(temporary_root, "input")
dir.create(input_directory)

file_a <- data.frame(
  participant = c("P1", "P1", "P1", "P2", "P2", "", "P3"),
  reading_time = c(
    "2026-01-01 00:00:00",
    "2026-01-01 00:10:00",
    "2026-01-01 00:40:00",
    "2026-01-01 00:00:00",
    "2026-01-01 00:05:00",
    "2026-01-01 00:15:00",
    NA_character_
  ),
  glucose_result = c("100", "120", "Low", "500", "High", "100", "90"),
  stringsAsFactors = FALSE
)
file_b <- data.frame(
  participant = c("P1", "P1", "P1", "P2", "P2", "P4", "P4"),
  reading_time = c(
    "2026-01-01 00:00:00",
    "2026-01-01 00:05:00",
    "2026-01-01 00:10:00",
    "2026-01-01 00:10:00",
    "2026-01-01 00:30:00",
    "2026-01-01 00:00:00",
    "2026-01-01 00:05:00"
  ),
  glucose_result = c("100", "110", "130", "not-a-number", "150", "100", "105"),
  stringsAsFactors = FALSE
)
input_a <- file.path(input_directory, "part-a.parquet")
input_b <- file.path(input_directory, "part-b.parquet")
write_parquet(file_a, input_a, compression = "zstd")
write_parquet(file_b, input_b, compression = "zstd")
input_checksums <- unname(tools::md5sum(c(input_a, input_b)))

base_profile <- list(
  project = "cross_file_partition_equivalence_test",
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
  mode = "audit_only"
)

memory_profile <- base_profile
memory_profile$output_directory <- file.path(temporary_root, "memory-results")
memory_profile$execution <- list(
  engine = "in_memory",
  max_rows_in_memory = 1000
)
memory_profile_path <- file.path(temporary_root, "memory-profile.yaml")
write_yaml(memory_profile, memory_profile_path)

partition_profile <- base_profile
partition_profile$output_directory <- file.path(
  temporary_root,
  "partition-results"
)
partition_profile$execution <- list(
  engine = "partitioned_hash",
  batch_size = 3,
  hash_buckets = 16,
  max_rows_per_bucket = 1000,
  input_fingerprint = "md5",
  keep_staging = FALSE,
  protected_output_confirmed = TRUE
)
partition_profile_path <- file.path(temporary_root, "partition-profile.yaml")
write_yaml(partition_profile, partition_profile_path)

run_script <- function(script_name, profile_path, capture = FALSE) {
  if (capture) {
    return(suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"),
      c(file.path(analysis_root, "scripts", script_name), profile_path),
      stdout = TRUE,
      stderr = TRUE
    )))
  }
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(file.path(analysis_root, "scripts", script_name), profile_path)
  )
  stopifnot(identical(status, 0L))
  invisible(NULL)
}

run_script("run_cgm_quality_audit.R", memory_profile_path)
run_script("audit_cgm.R", partition_profile_path)
stopifnot(identical(
  unname(tools::md5sum(c(input_a, input_b))),
  input_checksums
))

memory_run <- read_yaml(file.path(
  memory_profile$output_directory,
  "latest_run.yaml"
))$output_directory
partition_run <- read_yaml(file.path(
  partition_profile$output_directory,
  "latest_run.yaml"
))$output_directory

memory_summary <- fread(file.path(memory_run, "quality_summary.csv"))
partition_summary <- fread(file.path(partition_run, "quality_summary.csv"))
comparison_fields <- c(
  "rule_id", "execution_coverage", "result_status", "finding_count",
  "affected_records", "affected_participants"
)
setorder(memory_summary, rule_id)
setorder(partition_summary, rule_id)
stopifnot(identical(
  memory_summary[, ..comparison_fields],
  partition_summary[, ..comparison_fields]
))

stopifnot(
  partition_summary[rule_id == "DUP-001", finding_count] == 1,
  partition_summary[rule_id == "VALUE-001", finding_count] == 1,
  partition_summary[rule_id == "COMPLETE-001", finding_count] >= 1
)

memory_intervals <- as.data.table(read_parquet(file.path(
  memory_run,
  "participant_interval_profile.parquet"
)))
partition_intervals <- as.data.table(read_parquet(file.path(
  partition_run,
  "participant_interval_profile.parquet"
)))
partition_intervals[, hash_bucket_id := NULL]
setorder(memory_intervals, patient_id)
setorder(partition_intervals, patient_id)
stopifnot(identical(names(memory_intervals), names(partition_intervals)))
if (!identical(
  as.character(memory_intervals$patient_id),
  as.character(partition_intervals$patient_id)
)) {
  print(memory_intervals)
  print(partition_intervals)
}
stopifnot(identical(memory_intervals$patient_id, partition_intervals$patient_id))
numeric_interval_fields <- setdiff(names(memory_intervals), "patient_id")
for (field in numeric_interval_fields) {
  stopifnot(isTRUE(all.equal(
    memory_intervals[[field]],
    partition_intervals[[field]],
    tolerance = 1e-12,
    check.attributes = FALSE
  )))
}

issue_profile <- function(path) {
  issues <- as.data.table(read_parquet(path))
  result <- issues[, .(
    finding_count = .N,
    affected_records = sum(affected_record_count),
    affected_participants = uniqueN(patient_id[!is.na(patient_id) & nzchar(patient_id)])
  ), by = rule_id][order(rule_id)]
  setkey(result, NULL)
  result
}
memory_issue_profile <- issue_profile(file.path(
  memory_run,
  "quality_issues.parquet"
))
partition_issue_profile <- issue_profile(file.path(
  partition_run,
  "quality_issues.parquet"
))
if (!identical(memory_issue_profile, partition_issue_profile)) {
  print(memory_issue_profile)
  print(partition_issue_profile)
}
stopifnot(identical(memory_issue_profile, partition_issue_profile))

manifest <- read_yaml(file.path(partition_run, "run_manifest.yaml"))
stopifnot(
  identical(manifest$engine, "partitioned_hash"),
  identical(manifest$raw_input_modified, FALSE),
  identical(manifest$cleaned_dataset_created, FALSE),
  identical(manifest$partition_execution$sampling_used, FALSE),
  identical(
    manifest$partition_execution$complete_scan_row_invariant_passed,
    TRUE
  ),
  manifest$input$rows == nrow(file_a) + nrow(file_b),
  manifest$input$fingerprint_method == "md5",
  identical(manifest$device$profile_id, "dexcom_g6_api_v3_us"),
  identical(
    manifest$device$verification_status,
    "authoritative_documented"
  ),
  identical(manifest$versions$partitioned_audit_runner, "0.2.0"),
  nzchar(manifest$checksums$device_profiles_md5),
  identical(
    manifest$partition_execution$staging_location,
    "inside protected run output directory"
  ),
  !dir.exists(file.path(partition_run, ".sensitive_staging"))
)

input_manifest <- fread(file.path(partition_run, "input_file_manifest.csv"))
stopifnot(identical(input_manifest$md5, input_checksums))

# Unknown units must stop unit-dependent range and clinical-boundary checks in
# both engines. They must not produce misleading mg/dL findings.
assert_unknown_unit_behavior <- function(script_name, profile, output_name) {
  profile$project <- paste0("unknown_unit_", output_name)
  profile$glucose_unit <- "unknown"
  profile$output_directory <- file.path(temporary_root, output_name)
  profile_path <- file.path(temporary_root, paste0(output_name, ".yaml"))
  write_yaml(profile, profile_path)
  run_script(script_name, profile_path)
  run_directory <- read_yaml(file.path(
    profile$output_directory,
    "latest_run.yaml"
  ))$output_directory
  summary <- fread(file.path(run_directory, "quality_summary.csv"))
  issues <- as.data.table(read_parquet(file.path(
    run_directory,
    "quality_issues.parquet"
  )))
  stopifnot(
    summary[rule_id == "FILE-003", result_status] == "failed",
    summary[rule_id == "VALUE-004", result_status] == "skipped",
    summary[rule_id == "VALUE-004", execution_coverage] == "not_executed",
    summary[rule_id == "ANALYSIS-005", result_status] == "skipped",
    summary[rule_id == "ANALYSIS-005", execution_coverage] == "not_executed",
    !"VALUE-004" %in% issues$rule_id
  )
}
assert_unknown_unit_behavior(
  "run_cgm_quality_audit.R",
  memory_profile,
  "unknown-unit-memory-results"
)
assert_unknown_unit_behavior(
  "run_cgm_quality_audit_partitioned.R",
  partition_profile,
  "unknown-unit-partition-results"
)

# A declared bucket memory limit is a hard stop. The runner must not sample or
# silently downgrade the check to file-local behavior.
blocked_profile <- partition_profile
blocked_profile$project <- "partition_bucket_memory_stop_test"
blocked_profile$output_directory <- file.path(temporary_root, "blocked-results")
blocked_profile$execution$hash_buckets <- 1
blocked_profile$execution$max_rows_per_bucket <- 3
blocked_profile_path <- file.path(temporary_root, "blocked-profile.yaml")
write_yaml(blocked_profile, blocked_profile_path)
blocked_output <- run_script(
  "run_cgm_quality_audit_partitioned.R",
  blocked_profile_path,
  capture = TRUE
)
stopifnot(!is.null(attr(blocked_output, "status")))
blocked_runs <- list.dirs(
  blocked_profile$output_directory,
  recursive = FALSE,
  full.names = TRUE
)
stopifnot(length(blocked_runs) == 1L)
blocked_manifest <- read_yaml(file.path(blocked_runs[[1]], "run_manifest.yaml"))
stopifnot(
  identical(blocked_manifest$status, "blocked"),
  grepl("No sampling was performed", blocked_manifest$reason, fixed = TRUE),
  file.exists(file.path(blocked_runs[[1]], "oversized_buckets.csv")),
  !dir.exists(file.path(blocked_runs[[1]], ".sensitive_staging"))
)
stopifnot(identical(
  unname(tools::md5sum(c(input_a, input_b))),
  input_checksums
))

# Explicit retention is allowed only inside the run output and is labeled as
# sensitive. The parent temporary test directory removes this fixture later.
retained_profile <- partition_profile
retained_profile$project <- "explicit_sensitive_staging_retention_test"
retained_profile$output_directory <- file.path(
  temporary_root,
  "retained-staging-results"
)
retained_profile$execution$keep_staging <- TRUE
retained_profile_path <- file.path(temporary_root, "retained-profile.yaml")
write_yaml(retained_profile, retained_profile_path)
run_script("run_cgm_quality_audit_partitioned.R", retained_profile_path)
retained_run <- read_yaml(file.path(
  retained_profile$output_directory,
  "latest_run.yaml"
))$output_directory
retained_manifest <- read_yaml(file.path(retained_run, "run_manifest.yaml"))
retained_staging <- file.path(retained_run, "sensitive_staging")
stopifnot(
  identical(retained_manifest$partition_execution$staging_retained, TRUE),
  identical(
    retained_manifest$partition_execution$retained_staging_directory,
    "sensitive_staging"
  ),
  dir.exists(retained_staging),
  file.exists(file.path(retained_staging, ".cgm_partitioned_staging")),
  length(list.files(retained_staging, pattern = "[.]parquet$")) > 0
)

cat("Partitioned audit equivalence and safety test passed:", partition_run, "\n")
