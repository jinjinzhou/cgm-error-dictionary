#!/usr/bin/env Rscript

# Reproducible medium-scale validation. This is not a real-data benchmark; it verifies
# complete scanning, automatic partition sizing, and exact cross-file findings
# on a synthetic collection large enough to exercise multiple batches/buckets.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))

arguments <- commandArgs(trailingOnly = TRUE)
base_rows <- if (length(arguments)) as.integer(arguments[[1]]) else 1000000L
if (is.na(base_rows) || base_rows < 100000L) {
  stop("Base rows must be an integer of at least 100,000.", call. = FALSE)
}

participant_count <- 1000L
readings_per_participant <- as.integer(base_rows / participant_count)
base_rows <- participant_count * readings_per_participant
source_file_count <- 20L
duplicate_injections <- 100L
conflict_injections <- 100L

temporary_root <- tempfile("cgm-partition-scale-validation-")
dir.create(temporary_root, recursive = TRUE)
input_directory <- file.path(temporary_root, "input")
dir.create(input_directory)

participant_index <- rep(seq_len(participant_count), each = readings_per_participant)
reading_index <- rep(seq_len(readings_per_participant), participant_count)
base <- data.table(
  participant = sprintf("S%04d", participant_index),
  reading_time = as.POSIXct("2026-01-01 00:00:00", tz = "UTC") +
    (reading_index - 1L) * 300,
  glucose_result = 120 +
    (participant_index %% 17L) +
    25 * sin(reading_index / 30),
  source_file = ((participant_index * 31L + reading_index * 17L) %%
    source_file_count) + 1L
)

for (file_index in seq_len(source_file_count)) {
  write_parquet(
    base[source_file == file_index, .(
      participant,
      reading_time,
      glucose_result
    )],
    file.path(input_directory, sprintf("base-%02d.parquet", file_index)),
    compression = "zstd"
  )
}

duplicate_indices <- unique(as.integer(seq(
  1,
  nrow(base) / 3,
  length.out = duplicate_injections
)))
conflict_indices <- unique(as.integer(seq(
  nrow(base) * 2 / 3,
  nrow(base),
  length.out = conflict_injections
)))
stopifnot(
  length(duplicate_indices) == duplicate_injections,
  length(conflict_indices) == conflict_injections,
  !any(duplicate_indices %in% conflict_indices)
)

write_parquet(
  base[duplicate_indices, .(participant, reading_time, glucose_result)],
  file.path(input_directory, "injected-exact-duplicates.parquet"),
  compression = "zstd"
)
write_parquet(
  base[conflict_indices, .(
    participant,
    reading_time,
    glucose_result = glucose_result + 20
  )],
  file.path(input_directory, "injected-same-time-conflicts.parquet"),
  compression = "zstd"
)
rm(base, participant_index, reading_index)
invisible(gc())

validation_id <- paste0(
  "scale-validation-",
  format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
)
validation_root <- file.path(
  analysis_root,
  "results",
  "partitioned_audit_scale_validation",
  validation_id
)
dir.create(validation_root, recursive = TRUE)

profile <- list(
  project = "synthetic_partitioned_scale_validation",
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
  output_directory = file.path(validation_root, "audit-output"),
  execution = list(
    engine = "partitioned_hash",
    batch_size = 50000L,
    max_rows_per_bucket = 50000L,
    input_fingerprint = "metadata",
    keep_staging = FALSE,
    protected_output_confirmed = TRUE
  )
)
profile_path <- file.path(validation_root, "dataset_profile.yaml")
write_yaml(profile, profile_path)

input_files <- list.files(
  input_directory,
  pattern = "[.]parquet$",
  full.names = TRUE
)
input_checksums_before <- unname(tools::md5sum(input_files))
elapsed <- system.time({
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(file.path(analysis_root, "scripts", "audit_cgm.R"), profile_path)
  )
})
stopifnot(identical(status, 0L))
stopifnot(identical(
  unname(tools::md5sum(input_files)),
  input_checksums_before
))

run_directory <- read_yaml(file.path(
  profile$output_directory,
  "latest_run.yaml"
))$output_directory
manifest <- read_yaml(file.path(run_directory, "run_manifest.yaml"))
quality_summary <- fread(file.path(run_directory, "quality_summary.csv"))
partition_summary <- fread(file.path(
  run_directory,
  "partition_execution_summary.csv"
))
expected_rows <- base_rows + duplicate_injections + conflict_injections

stopifnot(
  manifest$input$rows == expected_rows,
  manifest$input$parquet_files == source_file_count + 2L,
  identical(
    manifest$partition_execution$complete_scan_row_invariant_passed,
    TRUE
  ),
  identical(manifest$partition_execution$sampling_used, FALSE),
  manifest$partition_execution$observed_maximum_bucket_rows <=
    profile$execution$max_rows_per_bucket,
  quality_summary[rule_id == "DUP-001", finding_count] ==
    duplicate_injections,
  quality_summary[rule_id == "DUP-001", affected_records] ==
    duplicate_injections,
  quality_summary[rule_id == "VALUE-001", finding_count] ==
    conflict_injections,
  quality_summary[rule_id == "VALUE-001", affected_records] ==
    2L * conflict_injections,
  quality_summary[rule_id == "COMPLETE-001", finding_count] == 0,
  sum(partition_summary$staged_rows) == expected_rows,
  identical(manifest$raw_input_modified, FALSE),
  identical(manifest$cleaned_dataset_created, FALSE)
)

validation_summary <- list(
  validation_id = validation_id,
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  purpose = "Medium-scale synthetic validation; not a large-scale performance claim.",
  status = "passed",
  base_rows = base_rows,
  total_rows_scanned = expected_rows,
  participants = participant_count,
  input_parquet_files = source_file_count + 2L,
  scanner_batch_size = profile$execution$batch_size,
  hash_buckets_selected = manifest$partition_execution$hash_buckets,
  active_hash_buckets = manifest$partition_execution$active_buckets,
  observed_maximum_bucket_rows =
    manifest$partition_execution$observed_maximum_bucket_rows,
  declared_maximum_bucket_rows = profile$execution$max_rows_per_bucket,
  elapsed_seconds = unname(elapsed[["elapsed"]]),
  exact_cross_file_findings = list(
    duplicate_groups_expected = duplicate_injections,
    duplicate_groups_observed = quality_summary[
      rule_id == "DUP-001",
      finding_count
    ],
    conflict_groups_expected = conflict_injections,
    conflict_groups_observed = quality_summary[
      rule_id == "VALUE-001",
      finding_count
    ]
  ),
  invariants = list(
    full_scan_row_count = TRUE,
    sampling_used = FALSE,
    source_checksums_unchanged = TRUE,
    bucket_memory_limit_respected = TRUE,
    raw_input_modified = FALSE,
    cleaned_dataset_created = FALSE
  ),
  audit_run_directory = run_directory
)
write_yaml(
  validation_summary,
  file.path(validation_root, "scale_validation_summary.yaml")
)
write_yaml(list(
  validation_id = validation_id,
  validation_directory = normalizePath(validation_root)
), file.path(
  analysis_root,
  "results",
  "partitioned_audit_scale_validation",
  "latest_run.yaml"
))

cat(
  "Partitioned scale validation passed:",
  normalizePath(validation_root),
  "\n"
)
