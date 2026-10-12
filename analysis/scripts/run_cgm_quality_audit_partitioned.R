#!/usr/bin/env Rscript

# Scale-safe audit engine for Parquet directories. Valid participant records are
# deterministically hash-partitioned so every row for one participant is
# processed together, regardless of source-file order. No sample substitutes
# for a complete audit.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(digest)
  library(dplyr)
  library(rlang)
  library(yaml)
})

main <- function() {

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_device_profiles.R"))
source(file.path(analysis_root, "R", "cgm_sequence_rules.R"))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "cgm_selective_missingness.R"))
source(file.path(analysis_root, "R", "cgm_shift_and_missingness_rules.R"))

arguments <- commandArgs(trailingOnly = TRUE)
if (!length(arguments)) {
  stop(
    "Usage: Rscript run_cgm_quality_audit_partitioned.R DATASET_PROFILE.yaml [ANALYSIS_CONFIG.yaml]",
    call. = FALSE
  )
}

dataset_profile_path <- normalizePath(arguments[[1]], mustWork = TRUE)
config_path <- if (length(arguments) >= 2L) {
  normalizePath(arguments[[2]], mustWork = TRUE)
} else {
  file.path(analysis_root, "config", "analysis_config.yaml")
}

config <- read_analysis_config(config_path)
checklist <- read_quality_checklist(config)
contract <- read_data_contract(config)
validate_quality_checklist(checklist)
validate_data_contract(contract)
device_registry <- read_device_profile_registry(config)
validate_device_profile_registry(device_registry, checklist)
profiles_path <- resolve_config_path(
  config$project$profiles_path,
  config$.config_path,
  must_work = TRUE
)
profiles <- yaml::read_yaml(profiles_path)
dataset_profile <- yaml::read_yaml(dataset_profile_path)

scalar_text <- function(value, field) {
  if (length(value) != 1L || is.na(value) || !nzchar(trimws(as.character(value)))) {
    stop(
      "Dataset profile field `", field,
      "` must contain one nonempty value.",
      call. = FALSE
    )
  }
  as.character(value)
}

required_profile_fields <- c(
  "project", "input", "columns", "time", "device", "glucose_unit",
  "profile", "mode", "output_directory"
)
missing_profile_fields <- setdiff(required_profile_fields, names(dataset_profile))
if (length(missing_profile_fields)) {
  stop(
    "Dataset profile is missing: ",
    paste(missing_profile_fields, collapse = ", "),
    call. = FALSE
  )
}
required_column_mappings <- c("patient_id", "timestamp", "glucose")
missing_column_mappings <- setdiff(
  required_column_mappings,
  names(dataset_profile$columns)
)
if (length(missing_column_mappings)) {
  stop(
    "Dataset profile is missing column mappings: ",
    paste(missing_column_mappings, collapse = ", "),
    call. = FALSE
  )
}

dataset_profile$project <- scalar_text(dataset_profile$project, "project")
dataset_profile$input$path <- scalar_text(dataset_profile$input$path, "input.path")
dataset_profile$input$format <- scalar_text(dataset_profile$input$format, "input.format")
dataset_profile$profile <- scalar_text(dataset_profile$profile, "profile")
dataset_profile$mode <- scalar_text(dataset_profile$mode, "mode")
dataset_profile$output_directory <- scalar_text(
  dataset_profile$output_directory,
  "output_directory"
)
dataset_profile$glucose_unit <- scalar_text(dataset_profile$glucose_unit, "glucose_unit")
dataset_profile$time$timezone <- scalar_text(dataset_profile$time$timezone, "time.timezone")
dataset_profile$time$timestamp_semantics <- scalar_text(
  dataset_profile$time$timestamp_semantics,
  "time.timestamp_semantics"
)
dataset_profile$device$profile_id <- scalar_text(
  dataset_profile$device$profile_id,
  "device.profile_id"
)
dataset_profile$columns <- lapply(names(dataset_profile$columns), function(column_name) {
  scalar_text(dataset_profile$columns[[column_name]], paste0("columns.", column_name))
}) |>
  stats::setNames(names(dataset_profile$columns))

if (anyDuplicated(unlist(dataset_profile$columns, use.names = FALSE))) {
  stop("Each source column may map to only one canonical field.", call. = FALSE)
}
if (!identical(tolower(dataset_profile$input$format), "parquet")) {
  stop("The partitioned runner currently supports Parquet input only.", call. = FALSE)
}
if (!identical(dataset_profile$mode, "audit_only")) {
  stop(
    "The partitioned runner is intentionally audit-only. No configured action may be applied.",
    call. = FALSE
  )
}
if (!dataset_profile$profile %in% names(profiles$profiles)) {
  stop("Unknown quality profile: ", dataset_profile$profile, call. = FALSE)
}
device_profile <- resolve_device_profile(dataset_profile, device_registry)
device_acquisition <- device_profile$parameters$acquisition %||% NULL
device_glucose <- device_profile$parameters$glucose %||% NULL
low_tokens <- tolower(unlist(
  device_glucose$low_tokens %||% character(),
  use.names = FALSE
))
high_tokens <- tolower(unlist(
  device_glucose$high_tokens %||% character(),
  use.names = FALSE
))

resolve_user_path <- function(path, base_file, must_work = FALSE) {
  if (is_absolute_path(path)) {
    return(normalizePath(path, mustWork = must_work))
  }
  normalizePath(file.path(dirname(base_file), path), mustWork = must_work)
}

positive_number <- function(value, fallback, field, integer = FALSE) {
  result <- suppressWarnings(as.numeric(value %||% fallback))
  if (length(result) != 1L || !is.finite(result) || result < 1) {
    stop(field, " must be one positive number.", call. = FALSE)
  }
  if (integer) result <- as.integer(result)
  result
}

input_path <- resolve_user_path(
  dataset_profile$input$path,
  dataset_profile_path,
  must_work = TRUE
)
input_files <- if (dir.exists(input_path)) {
  sort(list.files(
    input_path,
    pattern = "[.]parquet$",
    full.names = TRUE,
    recursive = TRUE
  ))
} else {
  input_path
}
if (!length(input_files) || any(!file.exists(input_files))) {
  stop("No readable Parquet input files were found.", call. = FALSE)
}

base_output_directory <- resolve_user_path(
  dataset_profile$output_directory,
  dataset_profile_path,
  must_work = FALSE
)
if (dir.exists(input_path)) {
  normalized_input_directory <- normalize_candidate_path(input_path)
  normalized_output_directory <- normalize_candidate_path(base_output_directory)
  if (identical(normalized_output_directory, normalized_input_directory) ||
      startsWith(
        normalized_output_directory,
        paste0(normalized_input_directory, "/")
      )) {
    stop(
      "The output directory must not equal or sit inside the input directory.",
      call. = FALSE
    )
  }
}
if (identical(dataset_profile$execution$protected_output_confirmed, FALSE)) {
  stop(
    paste(
      "The dataset profile says the output location has not been confirmed as",
      "protected. Run the footer-only preflight and set",
      "execution.protected_output_confirmed: true only after confirming access controls."
    ),
    call. = FALSE
  )
}
run_id <- paste0(
  "cgm-quality-audit-partitioned-",
  format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"),
  "-", Sys.getpid()
)
output_directory <- file.path(base_output_directory, run_id)
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

batch_size <- positive_number(
  dataset_profile$execution$batch_size,
  500000,
  "execution.batch_size",
  integer = TRUE
)
max_rows_per_bucket <- positive_number(
  dataset_profile$execution$max_rows_per_bucket %||%
    dataset_profile$execution$max_rows_in_memory,
  5000000,
  "execution.max_rows_per_bucket"
)
requested_hash_buckets <- dataset_profile$execution$hash_buckets
input_fingerprint_method <- tolower(as.character(
  dataset_profile$execution$input_fingerprint %||% "metadata"
))
if (!input_fingerprint_method %in% c("metadata", "md5")) {
  stop("execution.input_fingerprint must be metadata or md5.", call. = FALSE)
}
keep_staging <- isTRUE(dataset_profile$execution$keep_staging)

schema_results <- lapply(seq_along(input_files), function(file_index) {
  path <- input_files[[file_index]]
  tryCatch({
    reader <- arrow::ParquetFileReader$create(path)
    list(
      file_index = file_index,
      path = path,
      schema = reader$GetSchema(),
      rows = as.numeric(reader$num_rows),
      error = NULL
    )
  }, error = function(error) list(
    file_index = file_index,
    path = path,
    schema = NULL,
    rows = NA_real_,
    error = conditionMessage(error)
  ))
})

unreadable <- vapply(schema_results, function(result) {
  !is.null(result$error)
}, logical(1))
if (any(unreadable)) {
  error_file <- file.path(output_directory, "file_errors.csv")
  fwrite(data.table(
    source_file_ordinal = vapply(
      schema_results[unreadable],
      `[[`,
      numeric(1),
      "file_index"
    ),
    parser_error = vapply(
      schema_results[unreadable],
      `[[`,
      character(1),
      "error"
    )
  ), error_file)
  yaml::write_yaml(list(
    run_id = run_id,
    status = "blocked",
    engine = "partitioned_hash",
    rule_id = "FILE-001",
    reason = "One or more Parquet files could not be read; no sampling was performed.",
    error_file = "file_errors.csv"
  ), file.path(output_directory, "run_manifest.yaml"))
  stop("Audit blocked by unreadable Parquet input.", call. = FALSE)
}

required_source_columns <- unlist(
  dataset_profile$columns[required_column_mappings],
  use.names = FALSE
)
schema_missing <- rbindlist(lapply(schema_results, function(result) {
  missing <- setdiff(required_source_columns, names(result$schema))
  if (!length(missing)) return(NULL)
  data.table(
    source_file_ordinal = result$file_index,
    missing_columns = paste(missing, collapse = ";")
  )
}), fill = TRUE)
if (nrow(schema_missing)) {
  fwrite(schema_missing, file.path(output_directory, "schema_errors.csv"))
  yaml::write_yaml(list(
    run_id = run_id,
    status = "blocked",
    engine = "partitioned_hash",
    rule_id = "FILE-002",
    reason = "Required mapped columns are absent from one or more files; no sampling was performed.",
    schema_file = "schema_errors.csv"
  ), file.path(output_directory, "run_manifest.yaml"))
  stop("Audit blocked by missing required columns.", call. = FALSE)
}

row_count <- sum(vapply(schema_results, `[[`, numeric(1), "rows"))
if (is.null(requested_hash_buckets)) {
  estimated <- max(16, ceiling(1.5 * row_count / max_rows_per_bucket))
  hash_buckets <- 2^ceiling(log(estimated, base = 2))
} else {
  hash_buckets <- positive_number(
    requested_hash_buckets,
    128,
    "execution.hash_buckets",
    integer = TRUE
  )
}
if (!is.finite(hash_buckets) || hash_buckets > 4096) {
  stop(
    "Calculated hash bucket count exceeds 4096; use a database-backed adapter.",
    call. = FALSE
  )
}
hash_buckets <- as.integer(hash_buckets)

input_info <- file.info(input_files)
input_manifest <- data.table(
  file_order = seq_along(input_files),
  source_file = normalizePath(input_files),
  parquet_rows = vapply(schema_results, `[[`, numeric(1), "rows"),
  size_bytes = as.numeric(input_info$size),
  modified_utc = format(
    input_info$mtime,
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  ),
  fingerprint_method = input_fingerprint_method,
  md5 = if (input_fingerprint_method == "md5") {
    unname(tools::md5sum(input_files))
  } else {
    NA_character_
  }
)
fwrite(input_manifest, file.path(output_directory, "input_file_manifest.csv"))

profile_definition <- profiles$profiles[[dataset_profile$profile]]
selected_rule_ids <- if (identical(profile_definition$rule_selection, "all_applicable")) {
  vapply(checklist$rules, `[[`, character(1), "id")
} else {
  unlist(profile_definition$enabled_rule_ids, use.names = FALSE)
}
rule_by_id <- stats::setNames(
  checklist$rules,
  vapply(checklist$rules, `[[`, character(1), "id")
)

summary_rows <- rbindlist(lapply(selected_rule_ids, function(rule_id) {
  rule <- rule_by_id[[rule_id]]
  data.table(
    rule_id = rule_id,
    label = rule$label,
    category = rule$category,
    severity = rule$severity,
    certainty = rule$certainty,
    automation = rule$automation,
    default_action = rule$default_action,
    execution_coverage = "not_executed",
    result_status = "skipped",
    status_reason = "No handler is available in partitioned audit runner version 0.2.0.",
    finding_count = 0,
    affected_records = 0,
    affected_record_pct = 0,
    affected_participants = 0,
    affected_participant_pct = 0
  )
}))

label_rules_checked_outside_audit(summary_rows)

set_result <- function(rule_id, status, reason, coverage = "full") {
  target_rule_id <- rule_id
  summary_rows[rule_id == target_rule_id, `:=`(
    execution_coverage = coverage,
    result_status = status,
    status_reason = reason
  )]
}

issue_path <- file.path(output_directory, "quality_issues.parquet")
issue_writer <- NULL
issue_sink <- NULL
issue_writer_closed <- FALSE
issue_sequence <- stats::setNames(rep(0, length(selected_rule_ids)), selected_rule_ids)
finding_counts <- stats::setNames(rep(0, length(selected_rule_ids)), selected_rule_ids)
affected_record_counts <- stats::setNames(rep(0, length(selected_rule_ids)), selected_rule_ids)
affected_patient_sets <- stats::setNames(
  lapply(selected_rule_ids, function(unused) character()),
  selected_rule_ids
)
detected_utc <- as.POSIXct(Sys.time(), tz = "UTC")

close_issue_writer <- function() {
  if (!issue_writer_closed) {
    if (!is.null(issue_writer)) issue_writer$Close()
    if (!is.null(issue_sink)) issue_sink$close()
    issue_writer_closed <<- TRUE
  }
  invisible(NULL)
}

empty_issue_table <- function() {
  data.table(
    issue_id = character(),
    rule_id = character(),
    scope = character(),
    action = character(),
    action_applied = logical(),
    action_note = character(),
    result_status = character(),
    checklist_version = character(),
    processing_run_id = character(),
    pipeline_version = character(),
    detected_utc = as.POSIXct(character(), tz = "UTC"),
    patient_id = character(),
    timestamp = as.POSIXct(character(), tz = "UTC"),
    source_record_id = character(),
    original_value = character(),
    corrected_value = character(),
    reason = character(),
    severity = character(),
    certainty = character(),
    action_family = character(),
    affected_record_count = numeric()
  )
}

append_parquet_table <- function(table_data, writer_name) {
  table_data <- as.data.frame(table_data)
  arrow_table_data <- arrow::arrow_table(table_data)
  if (writer_name == "issue") {
    if (is.null(issue_writer)) {
      issue_sink <<- arrow::FileOutputStream$create(issue_path)
      properties <- arrow::ParquetWriterProperties$create(
        names(table_data),
        compression = config$outputs$compression
      )
      issue_writer <<- arrow::ParquetFileWriter$create(
        arrow_table_data$schema,
        issue_sink,
        properties
      )
    }
    issue_writer$WriteTable(arrow_table_data, max(1L, nrow(table_data)))
  } else {
    stop("Unknown append writer: ", writer_name, call. = FALSE)
  }
  invisible(NULL)
}

write_issues <- function(rule_id, issue_data, reason, scope = NULL,
                         original_value = NULL, corrected_value = NULL,
                         affected_record_count = NULL,
                         result_status_override = NULL) {
  if (!rule_id %in% selected_rule_ids || !nrow(issue_data)) {
    return(invisible(NULL))
  }
  rule <- rule_by_id[[rule_id]]
  n <- nrow(issue_data)
  patient_values <- if ("patient_id" %in% names(issue_data)) {
    as.character(issue_data$patient_id)
  } else rep(NA_character_, n)
  timestamp_values <- if ("timestamp" %in% names(issue_data)) {
    as.POSIXct(issue_data$timestamp, origin = "1970-01-01", tz = "UTC")
  } else as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC")
  record_values <- if ("source_record_id" %in% names(issue_data)) {
    as.character(issue_data$source_record_id)
  } else if (all(c("source_file_ordinal", "source_row_number") %in% names(issue_data))) {
    paste0(issue_data$source_file_ordinal, ":", issue_data$source_row_number)
  } else rep(NA_character_, n)
  original_values <- if (is.null(original_value)) {
    rep(NA_character_, n)
  } else if (length(original_value) == 1L) {
    rep(as.character(original_value), n)
  } else as.character(original_value)
  corrected_values <- if (is.null(corrected_value)) {
    rep(NA_character_, n)
  } else if (length(corrected_value) == 1L) {
    rep(as.character(corrected_value), n)
  } else as.character(corrected_value)
  affected_counts <- if (is.null(affected_record_count)) {
    rep(1, n)
  } else if (length(affected_record_count) == 1L) {
    rep(as.numeric(affected_record_count), n)
  } else as.numeric(affected_record_count)
  issue_result_status <- result_status_override %||% if (
    rule$certainty == "definite" && rule$default_action %in% c(
      "exclude_record", "exclude_conflict_group", "quarantine_file",
      "stop_pipeline"
    )
  ) "failed" else "warning"

  start_sequence <- issue_sequence[[rule_id]] + 1
  end_sequence <- issue_sequence[[rule_id]] + n
  issue_sequence[[rule_id]] <<- end_sequence
  result <- data.table(
    issue_id = sprintf(
      "%s-%08d",
      gsub("[^A-Za-z0-9]", "", rule_id),
      seq.int(start_sequence, end_sequence)
    ),
    rule_id = rep(rule_id, n),
    scope = rep(scope %||% rule$scope, n),
    action = rep(rule$default_action, n),
    action_applied = rep(FALSE, n),
    action_note = rep(
      "Configured default action; not applied by this audit-only run.",
      n
    ),
    result_status = rep(issue_result_status, n),
    checklist_version = rep(checklist$checklist$version, n),
    processing_run_id = rep(run_id, n),
    pipeline_version = rep(config$project$version, n),
    detected_utc = rep(detected_utc, n),
    patient_id = patient_values,
    timestamp = timestamp_values,
    source_record_id = record_values,
    original_value = original_values,
    corrected_value = corrected_values,
    reason = rep(reason, n),
    severity = rep(rule$severity, n),
    certainty = rep(rule$certainty, n),
    action_family = rep(
      checklist$checklist$action_families[[rule$default_action]],
      n
    ),
    affected_record_count = affected_counts
  )
  append_parquet_table(result, "issue")

  finding_counts[[rule_id]] <<- finding_counts[[rule_id]] + n
  affected_record_counts[[rule_id]] <<-
    affected_record_counts[[rule_id]] + sum(affected_counts, na.rm = TRUE)
  valid_issue_patients <- unique(patient_values[
    !is.na(patient_values) & nzchar(patient_values)
  ])
  if (length(valid_issue_patients)) {
    affected_patient_sets[[rule_id]] <<- union(
      affected_patient_sets[[rule_id]],
      valid_issue_patients
    )
  }
  invisible(NULL)
}

result_for_findings <- function(rule_id) {
  if (!finding_counts[[rule_id]]) return("passed")
  rule <- rule_by_id[[rule_id]]
  if (rule$certainty == "definite" && rule$default_action %in% c(
    "exclude_record", "exclude_conflict_group", "quarantine_file",
    "stop_pipeline"
  )) "failed" else "warning"
}

staging_root <- file.path(
  output_directory,
  if (keep_staging) "sensitive_staging" else ".sensitive_staging"
)
dir.create(staging_root, recursive = TRUE, showWarnings = FALSE)
staging_sentinel <- file.path(staging_root, ".cgm_partitioned_staging")
file.create(staging_sentinel)

staging_writers <- new.env(parent = emptyenv())
staging_sinks <- new.env(parent = emptyenv())
staging_bucket_rows <- numeric(hash_buckets)
staging_closed <- FALSE

append_staging_bucket <- function(bucket_id, bucket_data) {
  key <- as.character(bucket_id)
  output_path <- file.path(
    staging_root,
    sprintf("bucket-%04d.parquet", bucket_id)
  )
  table_data <- arrow::arrow_table(as.data.frame(bucket_data))
  if (!exists(key, envir = staging_writers, inherits = FALSE)) {
    sink <- arrow::FileOutputStream$create(output_path)
    properties <- arrow::ParquetWriterProperties$create(
      names(bucket_data),
      compression = config$outputs$compression
    )
    writer <- arrow::ParquetFileWriter$create(
      table_data$schema,
      sink,
      properties
    )
    assign(key, sink, envir = staging_sinks)
    assign(key, writer, envir = staging_writers)
  }
  get(key, envir = staging_writers)$WriteTable(
    table_data,
    max(1L, nrow(bucket_data))
  )
  staging_bucket_rows[[bucket_id]] <<-
    staging_bucket_rows[[bucket_id]] + nrow(bucket_data)
  invisible(NULL)
}

close_staging_writers <- function() {
  if (!staging_closed) {
    for (key in ls(staging_writers, all.names = TRUE)) {
      get(key, envir = staging_writers)$Close()
      get(key, envir = staging_sinks)$close()
    }
    staging_closed <<- TRUE
  }
  invisible(NULL)
}

cleanup_staging <- function() {
  # Compare with one canonical separator: on Windows dirname() returns
  # forward slashes while normalizePath() defaults to backslashes, and the
  # mismatch silently skipped this deletion of identifier-bearing staging.
  staging_is_direct_run_child <- dir.exists(staging_root) &&
    identical(
      normalizePath(dirname(staging_root), winslash = "/", mustWork = FALSE),
      normalizePath(output_directory, winslash = "/", mustWork = FALSE)
    ) &&
    identical(basename(staging_root), ".sensitive_staging")
  if (!keep_staging && staging_is_direct_run_child &&
      file.exists(staging_sentinel)) {
    unlink(staging_root, recursive = TRUE, force = TRUE)
    if (dir.exists(staging_root)) {
      # Lingering Arrow buffers can hold Windows file locks; release and retry.
      gc(verbose = FALSE)
      unlink(staging_root, recursive = TRUE, force = TRUE)
    }
    if (dir.exists(staging_root)) {
      warning(
        "Temporary participant partitions could not be deleted: ",
        staging_root,
        ". They contain identifiers; delete them manually before sharing ",
        "the run directory.",
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}

on.exit({
  try(close_staging_writers(), silent = TRUE)
  try(close_issue_writer(), silent = TRUE)
  try(cleanup_staging(), silent = TRUE)
}, add = TRUE)

set_result("FILE-001", "passed", "Every selected Parquet file exposed a readable footer and schema.")
set_result("FILE-002", "passed", "Every selected file contained the three required mapped columns.")

glucose_unit <- tolower(gsub(" ", "", dataset_profile$glucose_unit))
unit_supported <- glucose_unit %in% c("mg/dl", "mgdl", "mmol/l", "mmoll")
unit_is_mmol <- glucose_unit %in% c("mmol/l", "mmoll")
source(file.path(analysis_root, "R", "cgm_unit_checks.R"))
# FILE-003 row-level screen (detection only); buckets hold complete
# participants, so per-bucket runs equal whole-dataset runs.
unit_switch_min_run <- as.integer(
  rule_by_id[["FILE-003"]]$parameters$unit_switch_min_consecutive_readings %||% 12L
)
unit_screen_executed <- unit_supported &&
  device_rule_enabled(device_profile, "VALUE-004")
unit_switch_run_count <- 0
if (!unit_supported) {
  write_issues(
    "FILE-003",
    data.table(dummy = 1L),
    paste0("Unsupported or unknown glucose unit: ", dataset_profile$glucose_unit),
    scope = "file_or_record",
    original_value = dataset_profile$glucose_unit,
    affected_record_count = row_count,
    result_status_override = "failed"
  )
} else if (unit_is_mmol) {
  write_issues(
    "FILE-003",
    data.table(dummy = 1L),
    "The audit view converts the single declared mmol/L unit using multiplier 18; raw input remains unchanged.",
    scope = "file_or_record",
    original_value = dataset_profile$glucose_unit,
    corrected_value = "mg/dL",
    affected_record_count = row_count,
    result_status_override = "warning"
  )
}

timezone <- dataset_profile$time$timezone
timezone_known <- !is.na(timezone) && nzchar(timezone) && timezone != "unknown"
parse_timezone <- if (timezone_known) timezone else "UTC"
timestamp_semantics <- dataset_profile$time$timestamp_semantics
source_column_names <- unlist(dataset_profile$columns, use.names = FALSE)

parse_timestamp_vector <- function(raw_timestamp) {
  # Element-wise parsing (shared helper): one unparseable element must not
  # degrade every other timestamp to a date-only interpretation.
  parse_cgm_timestamps(raw_timestamp, parse_timezone)
}

scanned_rows <- 0
scan_error <- NULL
first_valid_timestamp <- as.POSIXct(NA, tz = "UTC")
last_valid_timestamp <- as.POSIXct(NA, tz = "UTC")
message(
  "Hash-partitioning ", format(row_count, big.mark = ","),
  " rows from ", length(input_files), " file(s) into ",
  hash_buckets, " participant buckets..."
)

for (file_ordinal in seq_along(input_files)) {
  path <- input_files[[file_ordinal]]
  file_result <- tryCatch({
    observed_columns <- names(schema_results[[file_ordinal]]$schema)
    columns_to_scan <- unique(c(
      required_source_columns,
      intersect(source_column_names, observed_columns)
    ))
    dataset <- arrow::open_dataset(path, format = "parquet")
    scanner <- arrow::Scanner$create(
      dataset,
      projection = columns_to_scan,
      use_threads = FALSE,
      batch_size = batch_size
    )
    batch_reader <- scanner$ToRecordBatchReader()
    source_row_offset <- 0

    repeat {
      batch <- batch_reader$read_next_batch()
      if (is.null(batch)) break
      data <- as.data.table(as.data.frame(batch))
      batch_rows <- nrow(data)
      if (!batch_rows) next
      data[, source_row_number := source_row_offset + seq_len(.N)]
      source_row_offset <- source_row_offset + batch_rows

      for (canonical_name in names(dataset_profile$columns)) {
        source_name <- dataset_profile$columns[[canonical_name]]
        if (source_name %in% names(data)) {
          setnames(data, source_name, canonical_name)
        }
      }

      raw_patient <- as.character(data$patient_id)
      patient_id <- trimws(raw_patient)
      invalid_patient <- is.na(patient_id) | !nzchar(patient_id)

      raw_timestamp <- data$timestamp
      parsed_timestamp <- parse_timestamp_vector(raw_timestamp)
      invalid_timestamp <- is.na(parsed_timestamp)
      valid_batch_timestamps <- parsed_timestamp[!invalid_timestamp]
      if (length(valid_batch_timestamps)) {
        batch_min_timestamp <- min(valid_batch_timestamps)
        batch_max_timestamp <- max(valid_batch_timestamps)
        if (is.na(first_valid_timestamp) ||
            batch_min_timestamp < first_valid_timestamp) {
          first_valid_timestamp <- batch_min_timestamp
        }
        if (is.na(last_valid_timestamp) ||
            batch_max_timestamp > last_valid_timestamp) {
          last_valid_timestamp <- batch_max_timestamp
        }
      }

      # Optional second clock, read as UTC unless it carries a zone designator.
      system_time <- if ("system_time" %in% names(data)) {
        parse_cgm_timestamps(data$system_time, "UTC")
      } else {
        as.POSIXct(rep(NA_real_, batch_rows), origin = "1970-01-01", tz = "UTC")
      }

      raw_glucose_token <- as.character(data$glucose)
      explicit_censor <- if ("glucose_censor" %in% names(data)) {
        tolower(trimws(as.character(data$glucose_censor)))
      } else rep("", batch_rows)
      normalized_glucose_token <- tolower(trimws(raw_glucose_token))
      inferred_censor <- fifelse(
        normalized_glucose_token %in% low_tokens,
        "low",
        fifelse(
          normalized_glucose_token %in% high_tokens,
          "high",
          "none"
        )
      )
      glucose_censor <- fifelse(
        explicit_censor %in% c("low", "high"),
        explicit_censor,
        inferred_censor
      )
      glucose_numeric <- suppressWarnings(as.numeric(raw_glucose_token))
      if (device_rule_enabled(device_profile, "VALUE-003")) {
        glucose_censor <- classify_numeric_censor_codes(
          glucose_numeric, glucose_censor, device_glucose,
          dataset_profile$glucose_unit
        )
      }
      if (device_rule_enabled(device_profile, "VALUE-003")) {
        glucose_numeric[glucose_censor == "low"] <-
          device_glucose$primary_censor_mapping_mg_dl$low
        glucose_numeric[glucose_censor == "high"] <-
          device_glucose$primary_censor_mapping_mg_dl$high
      }
      if (unit_is_mmol) {
        noncensored <- glucose_censor == "none" & is.finite(glucose_numeric)
        glucose_numeric[noncensored] <- glucose_numeric[noncensored] * 18
      }
      invalid_glucose <- !is.finite(glucose_numeric) & glucose_censor == "none"

      batch_audit <- data.table(
        patient_id = patient_id,
        raw_patient_id = raw_patient,
        timestamp = parsed_timestamp,
        system_time = system_time,
        raw_timestamp = as.character(raw_timestamp),
        raw_glucose = if ("glucose_original" %in% names(data)) {
          as.character(data$glucose_original)
        } else raw_glucose_token,
        glucose_censor = glucose_censor,
        glucose_value = glucose_numeric,
        invalid_patient = invalid_patient,
        invalid_timestamp = invalid_timestamp,
        invalid_glucose = invalid_glucose,
        source_file_ordinal = rep(file_ordinal, batch_rows),
        source_row_number = data$source_row_number
      )

      id_rows <- batch_audit[which(batch_audit$invalid_patient)]
      write_issues(
        "ID-001",
        id_rows,
        "Participant identifier is missing or blank.",
        scope = "record",
        original_value = id_rows$raw_patient_id
      )

      time_rows <- batch_audit[which(batch_audit$invalid_timestamp)]
      write_issues(
        "TIME-001",
        time_rows,
        "Timestamp is missing or could not be parsed.",
        scope = "record",
        original_value = time_rows$raw_timestamp
      )

      glucose_rows <- batch_audit[which(batch_audit$invalid_glucose)]
      write_issues(
        "VALUE-002",
        glucose_rows,
        "Glucose is missing, nonnumeric, or an unrecognized code.",
        scope = "record",
        original_value = glucose_rows$raw_glucose
      )

      if (unit_supported && device_rule_enabled(device_profile, "VALUE-004")) {
        out_of_bound_rows <- batch_audit[which(
          !batch_audit$invalid_glucose &
            is.finite(batch_audit$glucose_value) &
            (batch_audit$glucose_value < device_glucose$analytical_min_mg_dl |
               batch_audit$glucose_value > device_glucose$analytical_max_mg_dl)
        )]
        write_issues(
          "VALUE-004",
          out_of_bound_rows,
          paste0(
            "Numeric glucose is outside the device-profile analytical bounds of ",
            device_glucose$analytical_min_mg_dl, " to ",
            device_glucose$analytical_max_mg_dl, " mg/dL."
          ),
          scope = "record",
          original_value = out_of_bound_rows$raw_glucose
        )
      }

      staging <- batch_audit[which(!batch_audit$invalid_patient), .(
        patient_id,
        timestamp,
        system_time,
        glucose_value,
        glucose_censor,
        invalid_timestamp,
        invalid_glucose,
        source_file_ordinal,
        source_row_number
      )]
      if (nrow(staging)) {
        unique_ids <- unique(staging$patient_id)
        patient_hash <- digest::digest2int(unique_ids)
        unique_bucket <- as.integer(
          ((as.double(patient_hash) %% hash_buckets) + hash_buckets) %%
            hash_buckets
        ) + 1L
        staging[, bucket_id := unique_bucket[match(patient_id, unique_ids)]]
        for (bucket_id in sort(unique(staging$bucket_id))) {
          target_bucket_id <- bucket_id
          append_staging_bucket(
            bucket_id,
            staging[
              bucket_id == target_bucket_id,
              setdiff(names(staging), "bucket_id"),
              with = FALSE
            ]
          )
        }
      }

      scanned_rows <- scanned_rows + batch_rows
    }
    if (source_row_offset != schema_results[[file_ordinal]]$rows) {
      stop(
        "Scanned row count differs from Parquet metadata for file ordinal ",
        file_ordinal, "."
      )
    }
    TRUE
  }, error = function(error) {
    scan_error <<- list(
      source_file_ordinal = file_ordinal,
      message = conditionMessage(error)
    )
    FALSE
  })
  if (!file_result) break
  if (file_ordinal %% 25L == 0L || file_ordinal == length(input_files)) {
    message(
      "Staged file ", file_ordinal, "/", length(input_files),
      "; rows ", format(scanned_rows, big.mark = ",")
    )
  }
}

close_staging_writers()

if (!is.null(scan_error)) {
  close_issue_writer()
  fwrite(as.data.table(scan_error), file.path(output_directory, "scan_error.csv"))
  yaml::write_yaml(list(
    run_id = run_id,
    status = "blocked",
    engine = "partitioned_hash",
    rule_id = "FILE-001",
    reason = "A Parquet scan failed; no sample or partial audit result was substituted.",
    source_file_ordinal = scan_error$source_file_ordinal,
    error_file = "scan_error.csv"
  ), file.path(output_directory, "run_manifest.yaml"))
  stop("Partitioned audit blocked during input scan.", call. = FALSE)
}
if (scanned_rows != row_count) {
  close_issue_writer()
  yaml::write_yaml(list(
    run_id = run_id,
    status = "blocked",
    engine = "partitioned_hash",
    rule_id = "FILE-001",
    reason = paste0(
      "Complete-scan invariant failed: metadata rows=", row_count,
      "; scanned rows=", scanned_rows,
      ". No sample or partial result was substituted."
    )
  ), file.path(output_directory, "run_manifest.yaml"))
  stop("Complete-scan row invariant failed.", call. = FALSE)
}

active_bucket_ids <- which(staging_bucket_rows > 0)
oversized_buckets <- active_bucket_ids[
  staging_bucket_rows[active_bucket_ids] > max_rows_per_bucket
]
if (length(oversized_buckets)) {
  close_issue_writer()
  oversized_file <- file.path(output_directory, "oversized_buckets.csv")
  fwrite(data.table(
    bucket_id = oversized_buckets,
    rows = staging_bucket_rows[oversized_buckets],
    maximum_rows_per_bucket = max_rows_per_bucket
  ), oversized_file)
  yaml::write_yaml(list(
    run_id = run_id,
    status = "blocked",
    engine = "partitioned_hash",
    reason = paste0(
      length(oversized_buckets),
      " participant hash bucket(s) exceed the declared memory limit. No sampling was performed."
    ),
    recommended_action = "Increase hash_buckets or max_rows_per_bucket after a resource review; one very large participant may require a database-backed adapter.",
    oversized_bucket_file = "oversized_buckets.csv"
  ), file.path(output_directory, "run_manifest.yaml"))
  stop("Partitioned audit blocked by oversized participant bucket.", call. = FALSE)
}

interval_path <- file.path(
  output_directory,
  "participant_interval_profile.parquet"
)
interval_writer <- NULL
interval_sink <- NULL
interval_writer_closed <- FALSE

append_interval_profiles <- function(interval_data) {
  if (!nrow(interval_data)) return(invisible(NULL))
  table_data <- arrow::arrow_table(as.data.frame(interval_data))
  if (is.null(interval_writer)) {
    interval_sink <<- arrow::FileOutputStream$create(interval_path)
    properties <- arrow::ParquetWriterProperties$create(
      names(interval_data),
      compression = config$outputs$compression
    )
    interval_writer <<- arrow::ParquetFileWriter$create(
      table_data$schema,
      interval_sink,
      properties
    )
  }
  interval_writer$WriteTable(table_data, max(1L, nrow(interval_data)))
  invisible(NULL)
}

close_interval_writer <- function() {
  if (!interval_writer_closed) {
    if (!is.null(interval_writer)) interval_writer$Close()
    if (!is.null(interval_sink)) interval_sink$close()
    interval_writer_closed <<- TRUE
  }
  invisible(NULL)
}
on.exit(try(close_interval_writer(), silent = TRUE), add = TRUE)

valid_patient_count <- 0
participants_with_valid_time <- 0
regularity_threshold <- profile_definition$metric_estimand$minimum_pct_intervals_within_device_regularity %||% 99
source(file.path(analysis_root, "R", "cgm_coverage_checks.R"))
complete002_declared_window <- complete002_window(dataset_profile)
complete002_interval <- suppressWarnings(as.numeric(
  device_acquisition$nominal_interval_minutes %||% NA_real_
))
complete002_threshold <- as.numeric(
  rule_by_id[["COMPLETE-002"]]$parameters$primary_minimum_coverage_pct %||% 70
)
complete002_ready <- !is.null(complete002_declared_window) &&
  length(complete002_interval) == 1L && is.finite(complete002_interval) &&
  complete002_interval > 0
complete002_participants <- 0
time_semantics_incomplete <- !timezone_known || identical(timestamp_semantics, "unknown")
sequence_bounds_apply <- unit_supported &&
  device_rule_enabled(device_profile, "VALUE-004")
sequence_parameters <- cgm_sequence_rule_parameters(
  rule_by_id,
  analytical_min = if (sequence_bounds_apply) device_glucose$analytical_min_mg_dl else NA_real_,
  analytical_max = if (sequence_bounds_apply) device_glucose$analytical_max_mg_dl else NA_real_,
  system_time_anchors_bins = dataset_profile$time$system_time_anchors_bins %||% TRUE
)
sequence_rule_ids_selected <- intersect(CGM_SEQUENCE_RULE_IDS, selected_rule_ids)
# The two-clock rules count as executed when any bucket has a second clock.
sequence_any_system_clock <- FALSE
sequence_any_dup003 <- FALSE
# DUP-001 and VALUE-001 compare both clocks when any bucket has a system time.
any_system_clock <- FALSE
sequence_value005_not_assessed <- 0
# DUP-004 runs per bucket; COMPLETE-003 sums per-bucket stratum counts and
# is evaluated once after the last bucket.
dup004_selected <- "DUP-004" %in% selected_rule_ids
complete003_selected <- "COMPLETE-003" %in% selected_rule_ids
dup004_not_assessed <- 0
complete003_count_tables <- list()
complete003_not_assessed <- 0
complete003_assessed <- 0

message(
  "Processing ", length(active_bucket_ids),
  " complete participant bucket(s)..."
)
for (bucket_position in seq_along(active_bucket_ids)) {
  bucket_id <- active_bucket_ids[[bucket_position]]
  bucket_path <- file.path(
    staging_root,
    sprintf("bucket-%04d.parquet", bucket_id)
  )
  # mmap = FALSE: a memory-mapped staging file stays locked on Windows and
  # would silently defeat the post-run deletion of identifier-bearing
  # partitions.
  staged <- as.data.table(arrow::read_parquet(bucket_path, mmap = FALSE))
  derived_invalid_timestamp <- is.na(staged$timestamp)
  if (any(
    is.na(staged$invalid_timestamp) |
      staged$invalid_timestamp != derived_invalid_timestamp
  )) {
    stop(
      "Internal staging invariant failed for invalid_timestamp in bucket ",
      bucket_id,
      ".",
      call. = FALSE
    )
  }
  valid_patient_count <- valid_patient_count + uniqueN(staged$patient_id)

  if (time_semantics_incomplete) {
    time_semantic_issues <- staged[, .(
      affected_record_count = .N
    ), by = patient_id]
    write_issues(
      "TIME-002",
      time_semantic_issues,
      "Timezone or timestamp semantics are unknown; clock-cause checks cannot be adjudicated.",
      scope = "participant_session",
      original_value = paste(timezone, timestamp_semantics),
      affected_record_count = time_semantic_issues$affected_record_count,
      result_status_override = "warning"
    )
  }

  valid_for_keys <- staged[which(
    !staged$invalid_timestamp &
      !staged$invalid_glucose &
      is.finite(staged$glucose_value)
  )]
  if (nrow(valid_for_keys)) {
    # Keys follow the dictionary: participant, display time and system time
    # (NA on every row when only one clock is mapped).
    any_system_clock <- any_system_clock || any(!is.na(valid_for_keys$system_time))
    setorder(
      valid_for_keys,
      patient_id,
      timestamp,
      system_time,
      glucose_value,
      source_file_ordinal,
      source_row_number
    )
    exact_duplicate_groups <- valid_for_keys[, .(
      group_records = .N,
      source_file_ordinal = first(source_file_ordinal),
      source_row_number = first(source_row_number),
      original_value = as.character(first(glucose_value))
    ), by = .(patient_id, timestamp, system_time, glucose_value)][group_records > 1]
    write_issues(
      "DUP-001",
      exact_duplicate_groups,
      # Must match the reason pinned in cleaning_decision_policy.yaml (and
      # used by the in-memory runner): the detection variant is identical.
      "Exact duplicate patient-time-glucose group.",
      scope = "record",
      original_value = exact_duplicate_groups$original_value,
      affected_record_count = exact_duplicate_groups$group_records - 1
    )

    setorder(
      valid_for_keys,
      patient_id,
      timestamp,
      system_time,
      source_file_ordinal,
      source_row_number
    )
    conflict_groups <- valid_for_keys[, .(
      group_records = .N,
      distinct_glucose = uniqueN(glucose_value),
      minimum_glucose = min(glucose_value),
      maximum_glucose = max(glucose_value),
      source_file_ordinal = first(source_file_ordinal),
      source_row_number = first(source_row_number)
    ), by = .(patient_id, timestamp, system_time)][distinct_glucose > 1]
    if (nrow(conflict_groups)) {
      conflict_groups[, original_value := paste0(
        minimum_glucose,
        " to ",
        maximum_glucose
      )]
    }
    write_issues(
      "VALUE-001",
      conflict_groups,
      "More than one distinct glucose value occurs at the same participant timestamp.",
      scope = "conflict_group",
      original_value = conflict_groups$original_value,
      affected_record_count = conflict_groups$group_records
    )
  }

  # Sequence-dependent rules (TIME-003, DUP-002, DUP-003, TIME-004, BIN-001,
  # VALUE-005). Buckets hold complete participants, so per-bucket evaluation
  # equals whole-dataset evaluation. Detection only.
  if (length(sequence_rule_ids_selected)) {
    sequence_result <- detect_cgm_sequence_rules(
      staged[, .(
        patient_id,
        timestamp,
        system_time,
        glucose = fifelse(invalid_glucose, NA_real_, glucose_value),
        source_order = source_file_ordinal * 1e10 + source_row_number,
        source_file_ordinal,
        source_row_number
      )],
      sequence_parameters,
      id_columns = c("source_file_ordinal", "source_row_number")
    )
    sequence_any_system_clock <- sequence_any_system_clock ||
      sequence_result$executed[["DUP-002"]]
    sequence_any_dup003 <- sequence_any_dup003 ||
      sequence_result$executed[["DUP-003"]]
    sequence_value005_not_assessed <- sequence_value005_not_assessed +
      sequence_result$value005_participants_not_assessed
    for (sequence_rule_id in sequence_rule_ids_selected) {
      if (!sequence_result$executed[[sequence_rule_id]]) next
      rule_findings <- sequence_result$findings[[sequence_rule_id]]
      write_issues(
        sequence_rule_id,
        rule_findings,
        CGM_SEQUENCE_RULE_REASONS[[sequence_rule_id]],
        scope = cgm_sequence_rule_scope(sequence_rule_id),
        original_value = rule_findings$original_value,
        corrected_value = rule_findings$corrected_value,
        affected_record_count = rule_findings$group_records
      )
    }
  }
  if (dup004_selected || complete003_selected) {
    bucket_analysis_records <- if (length(sequence_rule_ids_selected)) {
      sequence_result$analysis_records
    } else {
      detect_cgm_sequence_rules(
        staged[, .(
          patient_id, timestamp, system_time,
          glucose = fifelse(invalid_glucose, NA_real_, glucose_value),
          source_order = source_file_ordinal * 1e10 + source_row_number,
          source_file_ordinal, source_row_number
        )],
        sequence_parameters,
        id_columns = c("source_file_ordinal", "source_row_number")
      )$analysis_records
    }
    if (dup004_selected) {
      dup004 <- detect_dup004_audit(
        bucket_analysis_records, rule_by_id,
        c("source_file_ordinal", "source_row_number")
      )
      dup004_not_assessed <- dup004_not_assessed + dup004$not_assessed
      write_issues(
        "DUP-004",
        dup004$findings,
        CGM_SHIFT_MISSINGNESS_REASONS[["DUP-004"]],
        scope = "participant_session",
        original_value = dup004$findings$original_value,
        affected_record_count = dup004$findings$group_records
      )
    }
    if (complete003_selected) {
      bucket_counts <- complete003_stratum_counts(bucket_analysis_records, config)
      complete003_count_tables[[length(complete003_count_tables) + 1L]] <- bucket_counts$counts
      complete003_not_assessed <- complete003_not_assessed + bucket_counts$not_assessed
      complete003_assessed <- complete003_assessed + bucket_counts$assessed
    }
  }

  censor_groups <- staged[which(
    staged$glucose_censor %in% c("low", "high")
  ), .(
    affected_record_count = .N,
    low_records = sum(glucose_censor == "low"),
    high_records = sum(glucose_censor == "high")
  ), by = patient_id]
  if (nrow(censor_groups)) {
    censor_groups[, original_value := paste0(
      "Low=", low_records,
      "; High=", high_records
    )]
  }
  if (device_rule_enabled(device_profile, "VALUE-003")) {
    write_issues(
      "VALUE-003",
      censor_groups,
      "Recognized device-censored values require preserved status and mapping sensitivity.",
      scope = "participant_window",
      original_value = censor_groups$original_value,
      affected_record_count = censor_groups$affected_record_count,
      result_status_override = "warning"
    )
  }

  if (unit_screen_executed && "FILE-003" %in% selected_rule_ids) {
    unit_switch_runs <- detect_unit_switch_runs(
      staged[, .(
        patient_id,
        timestamp,
        raw_value = fifelse(
          glucose_censor == "none" & !invalid_glucose,
          if (unit_is_mmol) glucose_value / 18 else glucose_value,
          NA_real_
        ),
        source_order = source_file_ordinal * 1e10 + source_row_number,
        source_file_ordinal,
        source_row_number
      )],
      declared_unit_is_mmol = unit_is_mmol,
      analytical_min_mg_dl = device_glucose$analytical_min_mg_dl,
      analytical_max_mg_dl = device_glucose$analytical_max_mg_dl,
      min_run = unit_switch_min_run,
      id_columns = c("source_file_ordinal", "source_row_number")
    )
    unit_switch_run_count <- unit_switch_run_count + nrow(unit_switch_runs)
    write_issues(
      "FILE-003",
      unit_switch_runs,
      FILE003_UNIT_SWITCH_REASON,
      scope = "file_or_record",
      original_value = unit_switch_runs$original_value,
      affected_record_count = unit_switch_runs$group_records,
      result_status_override = "failed"
    )
  }

  temporal <- staged[which(!staged$invalid_timestamp), .(
    patient_id,
    timestamp,
    source_file_ordinal,
    source_row_number
  )]
  if (nrow(temporal) && anyNA(temporal$timestamp)) {
    stop(
      "Internal temporal filter invariant failed in bucket ",
      bucket_id,
      ".",
      call. = FALSE
    )
  }
  if (nrow(temporal)) {
    setorder(
      temporal,
      patient_id,
      timestamp,
      source_file_ordinal,
      source_row_number
    )
    temporal[, gap_minutes := as.numeric(difftime(
      timestamp,
      shift(timestamp),
      units = "mins"
    )), by = patient_id]
    interval_profile <- temporal[, {
      gaps <- gap_minutes[is.finite(gap_minutes) & gap_minutes > 0]
      expected_lower <- device_acquisition$expected_interval_lower_minutes %||% NA_real_
      expected_upper <- device_acquisition$expected_interval_upper_minutes %||% NA_real_
      regularity_upper <- device_acquisition$regularity_upper_minutes %||% NA_real_
      gap_threshold <- device_acquisition$gap_threshold_minutes %||% NA_real_
      .(
        device_profile_id = device_profile$id,
        hash_bucket_id = bucket_id,
        n_records_with_valid_time = .N,
        n_intervals = length(gaps),
        median_gap_minutes = if (length(gaps)) median(gaps) else NA_real_,
        p95_gap_minutes = if (length(gaps)) as.numeric(quantile(
          gaps,
          0.95,
          names = FALSE
        )) else NA_real_,
        maximum_gap_minutes = if (length(gaps)) max(gaps) else NA_real_,
        expected_interval_lower_minutes = expected_lower,
        expected_interval_upper_minutes = expected_upper,
        regularity_upper_minutes = regularity_upper,
        gap_threshold_minutes = gap_threshold,
        pct_intervals_expected_range = if (length(gaps) &&
            is.finite(expected_lower) && is.finite(expected_upper)) {
          100 * mean(gaps >= expected_lower & gaps <= expected_upper)
        } else NA_real_,
        pct_intervals_within_regularity = if (length(gaps) &&
            is.finite(regularity_upper)) {
          100 * mean(gaps <= regularity_upper)
        } else NA_real_,
        gaps_over_device_threshold = if (is.finite(gap_threshold)) {
          sum(gaps > gap_threshold)
        } else NA_integer_,
        total_gap_minutes_over_device_threshold = if (is.finite(gap_threshold)) {
          sum(gaps[gaps > gap_threshold])
        } else NA_real_
      )
    }, by = patient_id]
    participants_with_valid_time <- participants_with_valid_time + nrow(interval_profile)
    append_interval_profiles(interval_profile)

    gap_findings <- interval_profile[
      is.finite(gaps_over_device_threshold) & gaps_over_device_threshold > 0
    ]
    if (nrow(gap_findings)) {
      gap_findings[, original_value := paste0(
        "gaps=", gaps_over_device_threshold,
        "; max_minutes=", round(maximum_gap_minutes, 3)
      )]
    }
    if (device_rule_enabled(device_profile, "COMPLETE-001")) {
      write_issues(
        "COMPLETE-001",
        gap_findings,
        paste0(
          "At least one adjacent interval exceeds the device-profile threshold of ",
          device_acquisition$gap_threshold_minutes, " minutes."
        ),
        scope = "participant_session",
        original_value = gap_findings$original_value,
        affected_record_count = gap_findings$gaps_over_device_threshold,
        result_status_override = "warning"
      )
    }

    irregular_findings <- interval_profile[
      is.finite(pct_intervals_within_regularity) &
        pct_intervals_within_regularity < regularity_threshold
    ]
    if (device_rule_enabled(device_profile, "ANALYSIS-003")) {
      write_issues(
        "ANALYSIS-003",
        irregular_findings,
        paste0(
          "Interval regularity is below the profile threshold of ",
          regularity_threshold, "% within ",
          device_acquisition$regularity_upper_minutes, " minutes."
        ),
        scope = "participant_window",
        original_value = irregular_findings$pct_intervals_within_regularity,
        affected_record_count = irregular_findings$n_records_with_valid_time,
        result_status_override = "warning"
      )
    }

    if (complete002_ready) {
      window_coverage <- compute_window_coverage(
        temporal, complete002_declared_window$days, complete002_interval
      )
      complete002_participants <- complete002_participants + nrow(window_coverage)
      low_coverage <- window_coverage[coverage_pct < complete002_threshold]
      write_issues(
        "COMPLETE-002",
        low_coverage,
        paste0(
          COMPLETE002_REASON_PREFIX, complete002_threshold, "% (",
          complete002_declared_window$days, " days from the first reading); reported only, no record is excluded."
        ),
        scope = "participant_window",
        original_value = complete002_original_value(low_coverage),
        affected_record_count = low_coverage$records_in_window,
        result_status_override = "warning"
      )
    }
  }

  if (bucket_position %% 25L == 0L ||
      bucket_position == length(active_bucket_ids)) {
    message(
      "Processed bucket ", bucket_position, "/", length(active_bucket_ids),
      "; valid participants ", format(valid_patient_count, big.mark = ",")
    )
  }
}

if (complete003_selected) {
  complete003 <- complete003_findings_from_counts(
    data.table::rbindlist(complete003_count_tables, use.names = TRUE),
    config
  )
  write_issues(
    "COMPLETE-003",
    complete003$findings,
    CGM_SHIFT_MISSINGNESS_REASONS[["COMPLETE-003"]],
    scope = "participant_or_dataset",
    original_value = complete003$findings$original_value,
    affected_record_count = complete003$findings$group_records
  )
}

if (is.null(interval_writer)) {
  empty_interval <- data.table(
    patient_id = character(),
    device_profile_id = character(),
    hash_bucket_id = integer(),
    n_records_with_valid_time = numeric(),
    n_intervals = numeric(),
    median_gap_minutes = numeric(),
    p95_gap_minutes = numeric(),
    maximum_gap_minutes = numeric(),
    expected_interval_lower_minutes = numeric(),
    expected_interval_upper_minutes = numeric(),
    regularity_upper_minutes = numeric(),
    gap_threshold_minutes = numeric(),
    pct_intervals_expected_range = numeric(),
    pct_intervals_within_regularity = numeric(),
    gaps_over_device_threshold = numeric(),
    total_gap_minutes_over_device_threshold = numeric()
  )
  arrow::write_parquet(
    empty_interval,
    interval_path,
    compression = config$outputs$compression
  )
  interval_writer_closed <- TRUE
} else {
  close_interval_writer()
}

if (is.null(issue_writer)) {
  arrow::write_parquet(
    empty_issue_table(),
    issue_path,
    compression = config$outputs$compression
  )
  issue_writer_closed <- TRUE
} else {
  close_issue_writer()
}

for (sequence_rule_id in sequence_rule_ids_selected) {
  rule_executed <- switch(
    sequence_rule_id,
    "DUP-002" = sequence_any_system_clock,
    "DUP-003" = sequence_any_dup003,
    TRUE
  )
  if (rule_executed) {
    set_result(
      sequence_rule_id,
      result_for_findings(sequence_rule_id),
      cgm_sequence_rule_status_text(
        sequence_rule_id, finding_counts[[sequence_rule_id]] > 0, TRUE,
        sequence_value005_not_assessed
      ),
      coverage = cgm_sequence_rule_coverage(
        sequence_rule_id, TRUE, sequence_value005_not_assessed
      )
    )
  } else {
    set_result(
      sequence_rule_id,
      "skipped",
      cgm_sequence_rule_status_text(
        sequence_rule_id, FALSE, FALSE,
        system_clock_mapped = sequence_any_system_clock
      ),
      coverage = "not_executed"
    )
  }
}

if (dup004_selected) {
  set_result(
    "DUP-004",
    result_for_findings("DUP-004"),
    cgm_shift_missingness_status_text("DUP-004", finding_counts[["DUP-004"]] > 0, dup004_not_assessed),
    coverage = cgm_shift_missingness_coverage("DUP-004", dup004_not_assessed)
  )
}
if (complete003_selected) {
  set_result(
    "COMPLETE-003",
    complete003_result_status(finding_counts[["COMPLETE-003"]] > 0, complete003_assessed),
    cgm_shift_missingness_status_text(
      "COMPLETE-003", finding_counts[["COMPLETE-003"]] > 0, complete003_not_assessed,
      complete003_assessed
    ),
    coverage = cgm_shift_missingness_coverage(
      "COMPLETE-003", complete003_not_assessed, complete003_assessed
    )
  )
}

set_result(
  "FILE-003",
  if (!unit_supported || unit_switch_run_count > 0) "failed" else if (unit_is_mmol) "warning" else "passed",
  if (!unit_supported) {
    "The declared glucose unit is unsupported; range checks and metric-definition checks were not executed."
  } else {
    file003_status_text(
      unit_supported, unit_is_mmol, unit_switch_run_count,
      unit_screen_executed, unit_switch_min_run
    )
  },
  coverage = "partial"
)
set_result(
  "ID-001",
  result_for_findings("ID-001"),
  if (finding_counts[["ID-001"]]) {
    "Missing or blank participant identifiers were detected; manifest and path consistency were not testable."
  } else {
    "No missing or blank participant identifiers were detected; manifest and path consistency were not testable."
  },
  coverage = "partial"
)
set_result(
  "TIME-001",
  result_for_findings("TIME-001"),
  if (finding_counts[["TIME-001"]]) {
    "Missing or unparseable timestamps were detected."
  } else "All timestamps were present and parseable."
)
if (time_semantics_incomplete) {
  set_result(
    "TIME-002",
    "warning",
    "Time semantics are incomplete; temporal summaries are descriptive only.",
    coverage = "partial"
  )
} else {
  set_result(
    "TIME-002",
    "not_applicable",
    "Only one canonical timestamp is mapped, so local-versus-system clock agreement cannot be tested.",
    coverage = "not_executed"
  )
}
set_result(
  "VALUE-002",
  result_for_findings("VALUE-002"),
  if (finding_counts[["VALUE-002"]]) {
    "Missing, nonnumeric, or unrecognized glucose values were detected."
  } else "All glucose tokens were numeric or recognized censor codes."
)
set_result(
  "DUP-001",
  result_for_findings("DUP-001"),
  paste0(
    if (finding_counts[["DUP-001"]]) {
      "Exact duplicate canonical patient-time-glucose groups were detected across all input files; "
    } else {
      "No exact duplicate canonical patient-time-glucose groups were detected across all input files; "
    },
    if (any_system_clock) "display time and system time were both compared" else "only one clock is mapped, so the system clock was not compared",
    "; source lineage was not compared."
  ),
  coverage = "partial"
)
set_result(
  "VALUE-001",
  result_for_findings("VALUE-001"),
  paste0(
    if (finding_counts[["VALUE-001"]]) {
      "Canonical same-timestamp glucose conflicts were detected across all input files; "
    } else {
      "No canonical same-timestamp glucose conflicts were detected across all input files; "
    },
    if (any_system_clock) "display time and system time were both compared." else "only one clock is mapped, so the system clock was not compared."
  ),
  coverage = if (any_system_clock) "full" else "partial"
)
if (device_rule_enabled(device_profile, "VALUE-003")) {
  set_result(
    "VALUE-003",
    if (finding_counts[["VALUE-003"]]) "warning" else "passed",
    if (finding_counts[["VALUE-003"]]) {
      paste0(
        "Recognized Low/High states were preserved and mapped under device profile `",
        device_profile$id, "`."
      )
    } else paste0("No recognized Low/High states were detected under device profile `", device_profile$id, "`.")
  )
} else {
  set_result(
    "VALUE-003",
    "skipped",
    paste0(
      "Device profile `", device_profile$id,
      "` does not authorize source-token inference or numerical censor mapping; original values were preserved."
    ),
    coverage = "not_executed"
  )
}
if (!device_rule_enabled(device_profile, "VALUE-004")) {
  set_result(
    "VALUE-004",
    "skipped",
    paste0(
      "Device profile `", device_profile$id,
      "` does not authorize device-specific analytical glucose bounds."
    ),
    coverage = "not_executed"
  )
} else if (unit_supported) {
  set_result(
    "VALUE-004",
    result_for_findings("VALUE-004"),
    if (finding_counts[["VALUE-004"]]) {
      "Out-of-bound numeric glucose values were detected after unit standardization."
    } else paste0(
      "No standardized glucose values were outside ",
      device_glucose$analytical_min_mg_dl, " to ",
      device_glucose$analytical_max_mg_dl, " mg/dL."
    )
  )
} else {
  set_result(
    "VALUE-004",
    "skipped",
    "Analytical glucose bounds cannot be interpreted until the source unit is known.",
    coverage = "not_executed"
  )
}
if (device_rule_enabled(device_profile, "COMPLETE-001")) {
  set_result(
    "COMPLETE-001",
    if (finding_counts[["COMPLETE-001"]]) "warning" else "passed",
    if (finding_counts[["COMPLETE-001"]]) {
      paste0(
        "Participants with cross-file or within-file gaps over ",
        device_acquisition$gap_threshold_minutes, " minutes were detected."
      )
    } else paste0(
      "No adjacent interval exceeded ",
      device_acquisition$gap_threshold_minutes,
      " minutes after global patient ordering."
    )
  )
} else {
  set_result(
    "COMPLETE-001",
    "skipped",
    paste0("Device profile `", device_profile$id, "` does not authorize cadence-based gap interpretation."),
    coverage = "not_executed"
  )
}
if (complete002_ready) {
  set_result(
    "COMPLETE-002",
    if (finding_counts[["COMPLETE-002"]]) "warning" else "passed",
    paste0(
      finding_counts[["COMPLETE-002"]], " of ", complete002_participants,
      " participants have under ", complete002_threshold, "% of the expected readings in the first ",
      complete002_declared_window$days, " days from their first reading."
    )
  )
} else {
  set_result(
    "COMPLETE-002",
    "skipped",
    if (is.null(complete002_declared_window)) {
      "Coverage requires a declared analysis window; none was supplied, so no denominator was invented."
    } else {
      paste0("Device profile `", device_profile$id, "` declares no nominal interval, so the expected number of readings is unknown.")
    },
    coverage = "not_executed"
  )
}
if (device_rule_enabled(device_profile, "ANALYSIS-003")) {
  set_result(
    "ANALYSIS-003",
    if (finding_counts[["ANALYSIS-003"]]) "warning" else "passed",
    if (finding_counts[["ANALYSIS-003"]]) {
      "Some participants require timing-aware metric sensitivity; this audit does not calculate alternate metric estimands."
    } else {
      "All participants with calculable intervals meet the device-profile regularity threshold; this audit does not calculate alternate metric estimands."
    },
    coverage = "partial"
  )
} else {
  set_result(
    "ANALYSIS-003",
    "skipped",
    paste0("Device profile `", device_profile$id, "` does not authorize cadence-based metric-regularity interpretation."),
    coverage = "not_executed"
  )
}
set_result(
  "ANALYSIS-004",
  "not_applicable",
  "A single-dataset audit cannot compare raw and cleaned observation windows.",
  coverage = "not_executed"
)
if (unit_supported) {
  set_result(
    "ANALYSIS-005",
    "passed",
    "Clinical boundaries were loaded from the cross-file-validated analysis configuration; downstream code, tables, and reports were not inspected by this run.",
    coverage = "partial"
  )
} else {
  set_result(
    "ANALYSIS-005",
    "skipped",
    "Clinical glucose boundaries cannot be applied until the source unit is known.",
    coverage = "not_executed"
  )
}
set_result(
  "PROV-001",
  "passed",
  "The runner is audit-only, writes to a new run directory, and removes temporary hash shards from that directory unless explicit sensitive retention is requested; broader storage immutability controls were not inspected.",
  coverage = "partial"
)
set_result(
  "PROV-002",
  "passed",
  paste0(
    "The runner records versions, configuration checksums, input ",
    input_fingerprint_method,
    " fingerprints, outputs, and a unique run identifier; external repository history was not inspected."
  ),
  coverage = "partial"
)

summary_rows[, `:=`(
  finding_count = as.numeric(finding_counts[rule_id]),
  affected_records = as.numeric(affected_record_counts[rule_id]),
  affected_participants = vapply(
    rule_id,
    function(id) length(affected_patient_sets[[id]]),
    numeric(1)
  )
)]
summary_rows[, `:=`(
  affected_record_pct = if (row_count > 0) {
    100 * affected_records / row_count
  } else NA_real_,
  affected_participant_pct = if (valid_patient_count > 0) {
    100 * affected_participants / valid_patient_count
  } else NA_real_
)]
summary_rows <- summary_rows[match(selected_rule_ids, rule_id)]

status_counts <- summary_rows[, .N, by = result_status]
coverage_counts <- summary_rows[, .N, by = execution_coverage]
quality_status <- if (any(summary_rows$result_status == "failed")) {
  "review_required_before_analysis"
} else if (any(summary_rows$result_status == "warning")) {
  "usable_only_with_documented_review"
} else if (any(summary_rows$execution_coverage != "full")) {
  "executed_checks_passed_with_scope_limits"
} else "passed"

fwrite(summary_rows, file.path(output_directory, "quality_summary.csv"))
fwrite(
  summary_rows[result_status %in% c("skipped", "not_applicable")],
  file.path(output_directory, "unexecuted_rules.csv")
)
fwrite(
  summary_rows[execution_coverage != "full"],
  file.path(output_directory, "scope_limited_rules.csv")
)
fwrite(data.table(
  bucket_id = seq_len(hash_buckets),
  staged_rows = staging_bucket_rows,
  active = staging_bucket_rows > 0,
  maximum_rows_per_bucket = max_rows_per_bucket
), file.path(output_directory, "partition_execution_summary.csv"))

format_timestamp <- function(value) {
  if (length(value) != 1L || is.na(value)) return(NA_character_)
  format(value, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
fwrite(data.table(
  project = dataset_profile$project,
  input_path = input_path,
  input_files = length(input_files),
  rows = row_count,
  valid_participants = valid_patient_count,
  participants_with_valid_time = participants_with_valid_time,
  first_valid_timestamp = format_timestamp(first_valid_timestamp),
  last_valid_timestamp = format_timestamp(last_valid_timestamp),
  declared_glucose_unit = dataset_profile$glucose_unit,
  declared_timezone = timezone,
  timestamp_semantics = timestamp_semantics,
  device_profile_id = device_profile$id,
  device_verification_status = device_profile$verification_status,
  selected_profile = dataset_profile$profile,
  mode = dataset_profile$mode,
  engine = "partitioned_hash",
  hash_buckets = hash_buckets,
  maximum_bucket_rows = if (length(active_bucket_ids)) {
    max(staging_bucket_rows[active_bucket_ids])
  } else 0,
  quality_status = quality_status
), file.path(output_directory, "dataset_summary.csv"))

manifest <- list(
  run_id = run_id,
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  status = quality_status,
  mode = "audit_only",
  engine = "partitioned_hash",
  raw_input_modified = FALSE,
  cleaned_dataset_created = FALSE,
  project = dataset_profile$project,
  selected_profile = dataset_profile$profile,
  device = device_profile_manifest(device_profile),
  input = list(
    path = input_path,
    parquet_files = length(input_files),
    rows = row_count,
    valid_participants = valid_patient_count,
    file_manifest = "input_file_manifest.csv",
    fingerprint_method = input_fingerprint_method
  ),
  partition_execution = list(
    hash_function = "digest::digest2int",
    invariant = "All nonblank rows for one participant map to exactly one bucket; checks are global across source files after within-bucket patient-time ordering.",
    hash_buckets = hash_buckets,
    active_buckets = length(active_bucket_ids),
    maximum_rows_per_bucket = max_rows_per_bucket,
    observed_maximum_bucket_rows = if (length(active_bucket_ids)) {
      max(staging_bucket_rows[active_bucket_ids])
    } else 0,
    scanner_batch_size = batch_size,
    complete_scan_row_invariant_passed = identical(
      as.numeric(scanned_rows),
      as.numeric(row_count)
    ),
    sampling_used = FALSE,
    staging_retained = keep_staging,
    staging_location = "inside protected run output directory",
    retained_staging_directory = if (keep_staging) {
      "sensitive_staging"
    } else NULL
  ),
  time = dataset_profile$time,
  glucose_unit = dataset_profile$glucose_unit,
  versions = list(
    analysis_configuration = config$project$version,
    checklist = checklist$checklist$version,
    data_contract = contract$contract$version,
    profile_catalog = profiles$profile_catalog$version,
    device_profile_registry = device_registry$device_profile_registry$version,
    partitioned_audit_runner = "0.2.0"
  ),
  result_status_counts = stats::setNames(
    as.list(status_counts$N),
    status_counts$result_status
  ),
  execution_coverage_counts = stats::setNames(
    as.list(coverage_counts$N),
    coverage_counts$execution_coverage
  ),
  findings = list(
    issue_rows = sum(finding_counts),
    rules_with_findings = sum(finding_counts > 0),
    affected_record_count_sum = sum(affected_record_counts)
  ),
  checksums = list(
    dataset_profile_md5 = unname(tools::md5sum(dataset_profile_path)),
    analysis_config_md5 = unname(tools::md5sum(config_path)),
    checklist_md5 = unname(tools::md5sum(resolve_config_path(
      config$project$checklist_path,
      config$.config_path,
      must_work = TRUE
    ))),
    data_contract_md5 = unname(tools::md5sum(resolve_config_path(
      config$project$data_contract_path,
      config$.config_path,
      must_work = TRUE
    ))),
    profiles_md5 = unname(tools::md5sum(profiles_path)),
    device_profiles_md5 = unname(tools::md5sum(
      device_registry$.registry_path
    )),
    runner_md5 = unname(tools::md5sum(normalizePath(script_path, mustWork = TRUE)))
  ),
  outputs = c(
    "input_file_manifest.csv",
    "dataset_summary.csv",
    "partition_execution_summary.csv",
    "participant_interval_profile.parquet",
    "quality_issues.parquet",
    "quality_summary.csv",
    "unexecuted_rules.csv",
    "scope_limited_rules.csv",
    "quality_report.md",
    "run_manifest.yaml"
  ),
  limitations = list(
    "Hash partitioning makes implemented patient-level checks global across files but does not add unavailable dual clocks, device sessions, clinical context, paired raw/cleaned data, or release governance.",
    "A governed device profile authorizes only listed audit interpretations; it does not establish device performance or clinical validity.",
    "Rules without handlers are reported as skipped; partially handled rules retain explicit claim boundaries.",
    "The issue log can contain participant identifiers and must remain under source-data access controls.",
    paste0(
      "Input fingerprint method was ", input_fingerprint_method,
      if (input_fingerprint_method == "metadata") {
        "; use md5 for a cryptographic release fingerprint."
      } else "."
    )
  )
)

report_lines <- c(
  paste0("# Partitioned CGM quality audit: ", dataset_profile$project),
  "",
  paste0("**Overall status:** `", quality_status, "`"),
  "",
  "## Dataset and grain",
  "",
  paste0(
    "The complete input contained ", format(row_count, big.mark = ","),
    " rows from ", format(valid_patient_count, big.mark = ","),
    " valid participant identifiers across ", length(input_files),
    " Parquet file(s). No sampling was used."
  ),
  "",
  "## Scale-safe execution",
  "",
  paste0(
    "All records for a participant were assigned to one of ", hash_buckets,
    " deterministic hash buckets. The largest bucket contained ",
    format(
      if (length(active_bucket_ids)) max(staging_bucket_rows[active_bucket_ids]) else 0,
      big.mark = ","
    ),
    " rows, below the declared limit of ",
    format(max_rows_per_bucket, big.mark = ","),
    ". Patient-time checks therefore span source-file boundaries."
  ),
  "",
  "## Checks performed",
  "",
  paste0(
    "Profile `", dataset_profile$profile, "` selected ",
    length(selected_rule_ids), " rules. Results: ",
    paste(paste0(status_counts$result_status, "=", status_counts$N), collapse = "; "),
    ". Execution coverage: ",
    paste(paste0(coverage_counts$execution_coverage, "=", coverage_counts$N), collapse = "; "),
    "."
  ),
  paste0(
    "Device profile `", device_profile$id, "` has verification status `",
    device_profile$verification_status, "`."
  ),
  "",
  "## Interpretation and next actions",
  "",
  "- Review every failed or warning rule before deriving clinical metrics.",
  "- A partial pass applies only to the subcheck described in `status_reason`.",
  "- Inspect `unexecuted_rules.csv` and `scope_limited_rules.csv`; these rules were not fully passed.",
  "- The `action` field is a configured recommendation; `action_applied` is false for every finding.",
  "- Keep outputs under source-data access controls because the issue log can contain participant identifiers.",
  "- This audit created no cleaned dataset and does not establish clinical validity."
)
writeLines(report_lines, file.path(output_directory, "quality_report.md"))
yaml::write_yaml(manifest, file.path(output_directory, "run_manifest.yaml"))
yaml::write_yaml(list(
  run_id = run_id,
  output_directory = normalizePath(output_directory)
), file.path(base_output_directory, "latest_run.yaml"))

cleanup_staging()

cat("Partitioned CGM audit completed\n")
cat("Overall status:", quality_status, "\n")
cat("Rows:", row_count, "\n")
cat("Valid participants:", valid_patient_count, "\n")
cat("Hash buckets:", hash_buckets, "\n")
cat("Sampling used: false\n")
cat("Issue rows:", sum(finding_counts), "\n")
cat("Output directory:", normalizePath(output_directory), "\n")
}

main()
