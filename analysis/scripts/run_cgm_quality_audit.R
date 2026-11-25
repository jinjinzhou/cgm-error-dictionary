#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(dplyr)
  library(rlang)
  library(yaml)
})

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
    "Usage: Rscript run_cgm_quality_audit.R DATASET_PROFILE.yaml [ANALYSIS_CONFIG.yaml]",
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
    stop("Dataset profile field `", field, "` must contain one nonempty value.", call. = FALSE)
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
  stop("This runner currently supports Parquet input only.", call. = FALSE)
}
if (!identical(dataset_profile$mode, "audit_only")) {
  stop(
    "This runner is intentionally audit-only. Set mode: audit_only; no raw data will be modified.",
    call. = FALSE
  )
}
if (!dataset_profile$profile %in% names(profiles$profiles)) {
  stop("Unknown quality profile: ", dataset_profile$profile, call. = FALSE)
}
device_profile <- resolve_device_profile(dataset_profile, device_registry)
device_acquisition <- device_profile$parameters$acquisition %||% NULL
device_glucose <- device_profile$parameters$glucose %||% NULL

resolve_user_path <- function(path, base_file, must_work = FALSE) {
  if (is_absolute_path(path)) {
    return(normalizePath(path, mustWork = must_work))
  }
  normalizePath(
    file.path(dirname(base_file), path),
    mustWork = must_work
  )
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
run_id <- paste0(
  "cgm-quality-audit-",
  format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"),
  "-", Sys.getpid()
)
output_directory <- file.path(base_output_directory, run_id)
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

schema_results <- lapply(input_files, function(path) {
  tryCatch(
    list(
      path = path,
      schema = arrow::ParquetFileReader$create(path)$GetSchema(),
      error = NULL
    ),
    error = function(error) list(
      path = path,
      schema = NULL,
      error = conditionMessage(error)
    )
  )
})
unreadable <- vapply(schema_results, function(result) {
  !is.null(result$error)
}, logical(1))
if (any(unreadable)) {
  error_file <- file.path(output_directory, "file_errors.csv")
  fwrite(data.table(
    source_file = vapply(
      schema_results[unreadable],
      `[[`,
      character(1),
      "path"
    ),
    parser_error = vapply(
      schema_results[unreadable],
      `[[`,
      character(1),
      "error"
    )
  ), error_file)
  yaml::write_yaml(
    list(
      run_id = run_id,
      status = "blocked",
      reason = "One or more Parquet files could not be read.",
      rule_id = "FILE-001",
      error_file = error_file
    ),
    file.path(output_directory, "run_manifest.yaml")
  )
  stop(
    "Audit blocked by unreadable Parquet files. See: ",
    error_file,
    call. = FALSE
  )
}

source_column_names <- unlist(
  dataset_profile$columns,
  use.names = FALSE
)
required_source_columns <- unlist(
  dataset_profile$columns[required_column_mappings],
  use.names = FALSE
)
schema_missing <- rbindlist(lapply(schema_results, function(result) {
  observed <- names(result$schema)
  missing <- setdiff(required_source_columns, observed)
  if (!length(missing)) return(NULL)
  data.table(
    source_file = result$path,
    missing_columns = paste(missing, collapse = ";")
  )
}), fill = TRUE)
if (nrow(schema_missing)) {
  schema_file <- file.path(output_directory, "schema_errors.csv")
  fwrite(schema_missing, schema_file)
  yaml::write_yaml(
    list(
      run_id = run_id,
      status = "blocked",
      reason = "Required mapped columns are absent from one or more files.",
      rule_id = "FILE-002",
      schema_file = schema_file
    ),
    file.path(output_directory, "run_manifest.yaml")
  )
  stop(
    "Audit blocked by missing required columns. See: ",
    schema_file,
    call. = FALSE
  )
}

input_file_info <- file.info(input_files)
input_file_manifest <- data.table(
  file_order = seq_along(input_files),
  source_file = normalizePath(input_files),
  size_bytes = as.numeric(input_file_info$size),
  modified_utc = format(
    input_file_info$mtime,
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  ),
  md5 = unname(tools::md5sum(input_files))
)
fwrite(input_file_manifest, file.path(output_directory, "input_file_manifest.csv"))

dataset <- arrow::open_dataset(input_files, format = "parquet")
available_optional_columns <- intersect(
  source_column_names,
  names(dataset$schema)
)
columns_to_collect <- unique(c(required_source_columns, available_optional_columns))
row_count <- dataset |>
  dplyr::summarise(n = dplyr::n()) |>
  dplyr::collect() |>
  dplyr::pull(n)
max_rows_in_memory <- suppressWarnings(as.numeric(
  dataset_profile$execution$max_rows_in_memory %||% 10000000
))
if (length(max_rows_in_memory) != 1L || !is.finite(max_rows_in_memory) ||
    max_rows_in_memory < 1) {
  stop("execution.max_rows_in_memory must be one positive number.", call. = FALSE)
}
if (row_count > max_rows_in_memory) {
  yaml::write_yaml(
    list(
      run_id = run_id,
      status = "blocked",
      reason = paste0(
        "Input has ", row_count, " rows, above the in-memory safety limit of ",
        max_rows_in_memory, ". No sampling was performed."
      ),
      recommended_action = "Use a warehouse/partition adapter or raise the limit only after a memory review."
    ),
    file.path(output_directory, "run_manifest.yaml")
  )
  stop(
    "Input exceeds the audit runner's explicit memory limit; no silent sample was used.",
    call. = FALSE
  )
}

message("Collecting ", format(row_count, big.mark = ","), " rows for audit...")
data <- collect_parquet_in_file_order(input_files, columns_to_collect)
setDT(data)
data[, source_record_index := .I]

for (canonical_name in names(dataset_profile$columns)) {
  source_name <- dataset_profile$columns[[canonical_name]]
  if (source_name %in% names(data)) {
    setnames(data, source_name, canonical_name)
  }
}

raw_patient <- as.character(data$patient_id)
patient_id <- trimws(raw_patient)
invalid_patient <- is.na(patient_id) | !nzchar(patient_id)

timezone <- dataset_profile$time$timezone
timezone_known <- !is.na(timezone) && nzchar(timezone) && timezone != "unknown"
parse_timezone <- if (timezone_known) timezone else "UTC"
raw_timestamp <- data$timestamp
# Element-wise parsing: one unparseable element (for example a nonexistent
# daylight-saving instant) must not degrade every other timestamp.
parsed_timestamp <- parse_cgm_timestamps(raw_timestamp, parse_timezone)
invalid_timestamp <- is.na(parsed_timestamp)
# Optional second clock (columns.system_time): the device system clock, read
# as UTC unless the value carries its own zone designator. Used only by the
# two-clock checks DUP-002 and DUP-003.
system_time <- if ("system_time" %in% names(data)) {
  parse_cgm_timestamps(data$system_time, "UTC")
} else {
  as.POSIXct(rep(NA_real_, nrow(data)), origin = "1970-01-01", tz = "UTC")
}

raw_glucose <- data$glucose
raw_glucose_token <- as.character(raw_glucose)
explicit_censor <- if ("glucose_censor" %in% names(data)) {
  tolower(trimws(as.character(data$glucose_censor)))
} else {
  rep("", nrow(data))
}
normalized_glucose_token <- tolower(trimws(raw_glucose_token))
low_tokens <- tolower(unlist(device_glucose$low_tokens %||% character(), use.names = FALSE))
high_tokens <- tolower(unlist(device_glucose$high_tokens %||% character(), use.names = FALSE))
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

glucose_unit <- tolower(gsub(" ", "", dataset_profile$glucose_unit))
unit_supported <- glucose_unit %in% c("mg/dl", "mgdl", "mmol/l", "mmoll")
unit_is_mmol <- glucose_unit %in% c("mmol/l", "mmoll")
if (unit_is_mmol) {
  noncensored <- glucose_censor == "none" & is.finite(glucose_numeric)
  glucose_numeric[noncensored] <- glucose_numeric[noncensored] * 18
}
invalid_glucose <- !is.finite(glucose_numeric) & glucose_censor == "none"

audit <- data.table(
  source_record_index = data$source_record_index,
  patient_id = patient_id,
  raw_patient_id = raw_patient,
  timestamp = parsed_timestamp,
  system_time = system_time,
  raw_timestamp = as.character(raw_timestamp),
  raw_glucose = if ("glucose_original" %in% names(data)) {
    as.character(data$glucose_original)
  } else {
    raw_glucose_token
  },
  glucose_censor = glucose_censor,
  glucose_mg_dl = glucose_numeric,
  invalid_patient = invalid_patient,
  invalid_timestamp = invalid_timestamp,
  invalid_glucose = invalid_glucose
)

profile_definition <- profiles$profiles[[dataset_profile$profile]]
selected_rule_ids <- if (identical(
  profile_definition$rule_selection,
  "all_applicable"
)) {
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
    status_reason = "No handler is available in audit runner version 0.2.0.",
    finding_count = 0L,
    affected_records = 0,
    affected_record_pct = 0,
    affected_participants = 0L,
    affected_participant_pct = 0
  )
}))

label_rules_checked_outside_audit(summary_rows)

set_result <- function(rule_id, status, reason, coverage = "full") {
  target_rule_id <- rule_id
  if (!coverage %in% c("full", "partial", "not_executed")) {
    stop("Invalid execution coverage: ", coverage, call. = FALSE)
  }
  summary_rows[rule_id == target_rule_id, `:=`(
    execution_coverage = coverage,
    result_status = status,
    status_reason = reason
  )]
}

issue_tables <- list()
add_issues <- function(rule_id, issue_data, reason, scope = NULL,
                       original_value = NULL, corrected_value = NULL,
                       affected_record_count = NULL) {
  if (!nrow(issue_data)) return(invisible(NULL))
  rule <- rule_by_id[[rule_id]]
  n <- nrow(issue_data)
  patient_values <- if ("patient_id" %in% names(issue_data)) {
    as.character(issue_data$patient_id)
  } else rep(NA_character_, n)
  timestamp_values <- if ("timestamp" %in% names(issue_data)) {
    as.POSIXct(issue_data$timestamp, origin = "1970-01-01", tz = "UTC")
  } else as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC")
  record_values <- if ("source_record_index" %in% names(issue_data)) {
    as.character(issue_data$source_record_index)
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
  issue_tables[[length(issue_tables) + 1L]] <<- data.table(
    issue_id = NA_character_,
    rule_id = rule_id,
    scope = scope %||% rule$scope,
    action = rule$default_action,
    action_applied = FALSE,
    action_note = "Configured default action; not applied by this audit-only run.",
    result_status = NA_character_,
    checklist_version = checklist$checklist$version,
    processing_run_id = run_id,
    pipeline_version = config$project$version,
    detected_utc = as.POSIXct(Sys.time(), tz = "UTC"),
    patient_id = patient_values,
    timestamp = timestamp_values,
    source_record_id = record_values,
    original_value = original_values,
    corrected_value = corrected_values,
    reason = rep(reason, n),
    severity = rule$severity,
    certainty = rule$certainty,
    action_family = checklist$checklist$action_families[[rule$default_action]],
    affected_record_count = affected_counts
  )
  invisible(NULL)
}

result_for_findings <- function(rule_id, findings) {
  rule <- rule_by_id[[rule_id]]
  if (!findings) return("passed")
  if (rule$certainty == "definite" && rule$default_action %in% c(
    "exclude_record", "exclude_conflict_group", "quarantine_file",
    "stop_pipeline"
  )) "failed" else "warning"
}

set_result("FILE-001", "passed", "Every selected Parquet file exposed a readable schema.")
set_result("FILE-002", "passed", "Every selected file contained the three required mapped columns.")

source(file.path(analysis_root, "R", "cgm_unit_checks.R"))
# FILE-003 row-level screen (detection only): a sustained run of readings
# whose values fit the other unit. Needs the device-profile analytical bounds.
unit_switch_min_run <- as.integer(
  rule_by_id[["FILE-003"]]$parameters$unit_switch_min_consecutive_readings %||% 12L
)
unit_screen_executed <- unit_supported &&
  device_rule_enabled(device_profile, "VALUE-004")
unit_switch_runs <- if (unit_screen_executed) {
  detect_unit_switch_runs(
    audit[!invalid_patient, .(
      patient_id,
      timestamp,
      raw_value = fifelse(
        glucose_censor == "none" & !invalid_glucose,
        if (unit_is_mmol) glucose_mg_dl / 18 else glucose_mg_dl,
        NA_real_
      ),
      source_order = source_record_index,
      source_record_index
    )],
    declared_unit_is_mmol = unit_is_mmol,
    analytical_min_mg_dl = device_glucose$analytical_min_mg_dl,
    analytical_max_mg_dl = device_glucose$analytical_max_mg_dl,
    min_run = unit_switch_min_run,
    id_columns = "source_record_index"
  )
} else {
  data.table()
}
if (nrow(unit_switch_runs)) {
  add_issues(
    "FILE-003",
    unit_switch_runs,
    FILE003_UNIT_SWITCH_REASON,
    scope = "file_or_record",
    original_value = unit_switch_runs$original_value,
    affected_record_count = unit_switch_runs$group_records
  )
}

if (!unit_supported) {
  unit_issue <- data.table(dummy = 1L)
  add_issues(
    "FILE-003",
    unit_issue,
    paste0("Unsupported or unknown glucose unit: ", dataset_profile$glucose_unit),
    scope = "file_or_record",
    original_value = dataset_profile$glucose_unit,
    affected_record_count = row_count
  )
} else if (unit_is_mmol) {
  unit_issue <- data.table(dummy = 1L)
  add_issues(
    "FILE-003",
    unit_issue,
    "mmol/L values were converted in the audit view using multiplier 18; raw input was unchanged.",
    scope = "file_or_record",
    original_value = dataset_profile$glucose_unit,
    corrected_value = "mg/dL",
    affected_record_count = row_count
  )
}
set_result(
  "FILE-003",
  if (!unit_supported || nrow(unit_switch_runs)) "failed" else if (unit_is_mmol) "warning" else "passed",
  file003_status_text(
    unit_supported, unit_is_mmol, nrow(unit_switch_runs),
    unit_screen_executed, unit_switch_min_run
  ),
  coverage = "partial"
)

id_rows <- audit[invalid_patient]
add_issues(
  "ID-001",
  id_rows,
  "Participant identifier is missing or blank.",
  scope = "record",
  original_value = id_rows$raw_patient_id
)
set_result(
  "ID-001",
  result_for_findings("ID-001", nrow(id_rows) > 0),
  if (nrow(id_rows)) "Missing or blank participant identifiers were detected; manifest and path consistency were not testable." else "No missing or blank participant identifiers were detected; manifest and path consistency were not testable.",
  coverage = "partial"
)

time_rows <- audit[invalid_timestamp]
add_issues(
  "TIME-001",
  time_rows,
  "Timestamp is missing or could not be parsed.",
  scope = "record",
  original_value = time_rows$raw_timestamp
)
set_result(
  "TIME-001",
  result_for_findings("TIME-001", nrow(time_rows) > 0),
  if (nrow(time_rows)) "Missing or unparseable timestamps were detected." else "All timestamps were present and parseable."
)

if (!timezone_known || identical(
  as.character(dataset_profile$time$timestamp_semantics),
  "unknown"
)) {
  time_semantic_issue <- audit[!invalid_patient, .(
    affected_record_count = .N
  ), by = patient_id]
  if (!nrow(time_semantic_issue)) {
    time_semantic_issue <- data.table(
      patient_id = NA_character_,
      affected_record_count = row_count
    )
  }
  add_issues(
    "TIME-002",
    time_semantic_issue,
    "Timezone or timestamp semantics are unknown; clock-cause checks cannot be adjudicated.",
    scope = "participant_session",
    original_value = paste(timezone, dataset_profile$time$timestamp_semantics),
    affected_record_count = time_semantic_issue$affected_record_count
  )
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

glucose_rows <- audit[invalid_glucose]
add_issues(
  "VALUE-002",
  glucose_rows,
  "Glucose is missing, nonnumeric, or an unrecognized code.",
  scope = "record",
  original_value = glucose_rows$raw_glucose
)
set_result(
  "VALUE-002",
  result_for_findings("VALUE-002", nrow(glucose_rows) > 0),
  if (nrow(glucose_rows)) "Missing, nonnumeric, or unrecognized glucose values were detected." else "All glucose tokens were numeric or recognized censor codes."
)

valid_for_keys <- audit[
  !invalid_patient & !invalid_timestamp & !invalid_glucose &
    is.finite(glucose_mg_dl)
]
# DUP-001 and VALUE-001 compare both clocks, as the dictionary defines them.
# Without a mapped system clock, system_time is NA on every row and the key
# reduces to participant and display time.
two_clocks <- any(!is.na(audit$system_time))
clock_note <- if (two_clocks) {
  "display time and system time were both compared"
} else "only one clock is mapped, so the system clock was not compared"
exact_duplicate_groups <- valid_for_keys[, .(
  group_records = .N,
  first_source_record_index = min(source_record_index)
), by = .(patient_id, timestamp, system_time, glucose_mg_dl)][group_records > 1L]
if (nrow(exact_duplicate_groups)) {
  duplicate_issue_data <- exact_duplicate_groups[, .(
    patient_id,
    timestamp,
    source_record_index = first_source_record_index,
    group_records,
    glucose_mg_dl
  )]
  add_issues(
    "DUP-001",
    duplicate_issue_data,
    "Exact duplicate patient-time-glucose group.",
    scope = "record",
    original_value = duplicate_issue_data$glucose_mg_dl,
    affected_record_count = duplicate_issue_data$group_records - 1L
  )
}
set_result(
  "DUP-001",
  result_for_findings("DUP-001", nrow(exact_duplicate_groups) > 0),
  paste0(
    if (nrow(exact_duplicate_groups)) "Exact duplicate canonical patient-time-glucose groups were detected; " else "No exact duplicate canonical patient-time-glucose groups were detected; ",
    clock_note, "; source lineage was not compared."
  ),
  coverage = "partial"
)

conflict_groups <- valid_for_keys[, .(
  group_records = .N,
  distinct_glucose = uniqueN(glucose_mg_dl),
  minimum_glucose = min(glucose_mg_dl),
  maximum_glucose = max(glucose_mg_dl),
  first_source_record_index = min(source_record_index)
), by = .(patient_id, timestamp, system_time)][distinct_glucose > 1L]
if (nrow(conflict_groups)) {
  conflict_issue_data <- conflict_groups[, .(
    patient_id,
    timestamp,
    source_record_index = first_source_record_index,
    group_records,
    original_value = paste0(minimum_glucose, " to ", maximum_glucose)
  )]
  add_issues(
    "VALUE-001",
    conflict_issue_data,
    "More than one distinct glucose value occurs at the same participant timestamp.",
    scope = "conflict_group",
    original_value = conflict_issue_data$original_value,
    affected_record_count = conflict_issue_data$group_records
  )
}
set_result(
  "VALUE-001",
  result_for_findings("VALUE-001", nrow(conflict_groups) > 0),
  paste0(
    if (nrow(conflict_groups)) "Canonical same-timestamp glucose conflicts were detected; " else "No canonical same-timestamp glucose conflicts were detected; ",
    clock_note, "."
  ),
  coverage = if (two_clocks) "full" else "partial"
)

censor_groups <- audit[glucose_censor %in% c("low", "high"), .(
  affected_record_count = .N,
  low_records = sum(glucose_censor == "low"),
  high_records = sum(glucose_censor == "high")
), by = patient_id]
if (device_rule_enabled(device_profile, "VALUE-003") && nrow(censor_groups)) {
  censor_issue_data <- censor_groups[, .(
    patient_id,
    original_value = paste0("Low=", low_records, "; High=", high_records),
    affected_record_count
  )]
  add_issues(
    "VALUE-003",
    censor_issue_data,
    "Recognized device-censored values require preserved status and mapping sensitivity.",
    scope = "participant_window",
    original_value = censor_issue_data$original_value,
    affected_record_count = censor_issue_data$affected_record_count
  )
}
if (device_rule_enabled(device_profile, "VALUE-003")) {
  set_result(
    "VALUE-003",
    if (nrow(censor_groups)) "warning" else "passed",
    if (nrow(censor_groups)) {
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
  out_of_bound_rows <- audit[
    is.finite(glucose_mg_dl) &
      (glucose_mg_dl < device_glucose$analytical_min_mg_dl |
         glucose_mg_dl > device_glucose$analytical_max_mg_dl)
  ]
  add_issues(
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
  set_result(
    "VALUE-004",
    result_for_findings("VALUE-004", nrow(out_of_bound_rows) > 0),
    if (nrow(out_of_bound_rows)) "Out-of-bound numeric glucose values were detected." else paste0(
      "No numeric glucose values were outside ",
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

# Sequence-dependent rules (TIME-003, DUP-002, DUP-003, TIME-004, BIN-001,
# VALUE-005). Detection only; every finding routes to human review.
sequence_bounds_apply <- unit_supported &&
  device_rule_enabled(device_profile, "VALUE-004")
sequence_parameters <- cgm_sequence_rule_parameters(
  rule_by_id,
  analytical_min = if (sequence_bounds_apply) device_glucose$analytical_min_mg_dl else NA_real_,
  analytical_max = if (sequence_bounds_apply) device_glucose$analytical_max_mg_dl else NA_real_,
  system_time_anchors_bins = dataset_profile$time$system_time_anchors_bins %||% TRUE
)
sequence_result <- detect_cgm_sequence_rules(
  audit[!invalid_patient, .(
    patient_id,
    timestamp,
    system_time,
    glucose = fifelse(invalid_glucose, NA_real_, glucose_mg_dl),
    source_order = source_record_index,
    source_record_index
  )],
  sequence_parameters,
  id_columns = "source_record_index"
)
for (sequence_rule_id in intersect(CGM_SEQUENCE_RULE_IDS, selected_rule_ids)) {
  rule_findings <- sequence_result$findings[[sequence_rule_id]]
  rule_executed <- sequence_result$executed[[sequence_rule_id]]
  if (rule_executed) {
    add_issues(
      sequence_rule_id,
      rule_findings,
      CGM_SEQUENCE_RULE_REASONS[[sequence_rule_id]],
      scope = cgm_sequence_rule_scope(sequence_rule_id),
      original_value = rule_findings$original_value,
      corrected_value = rule_findings$corrected_value,
      affected_record_count = rule_findings$group_records
    )
  }
  set_result(
    sequence_rule_id,
    if (!rule_executed) "skipped" else result_for_findings(
      sequence_rule_id, nrow(rule_findings) > 0
    ),
    cgm_sequence_rule_status_text(
      sequence_rule_id, nrow(rule_findings) > 0, rule_executed,
      sequence_result$value005_participants_not_assessed,
      system_clock_mapped = two_clocks
    ),
    coverage = cgm_sequence_rule_coverage(
      sequence_rule_id, rule_executed,
      sequence_result$value005_participants_not_assessed
    )
  )
}

# DUP-004 and COMPLETE-003, on the records the sequence rules left in place.
# Detection only: DUP-004 routes to human review, COMPLETE-003 is carried
# forward as an analysis review item.
analysis_records <- sequence_result$analysis_records
if ("DUP-004" %in% selected_rule_ids) {
  dup004 <- detect_dup004_audit(analysis_records, rule_by_id, "source_record_index")
  add_issues(
    "DUP-004",
    dup004$findings,
    CGM_SHIFT_MISSINGNESS_REASONS[["DUP-004"]],
    scope = "participant_session",
    original_value = dup004$findings$original_value,
    affected_record_count = dup004$findings$group_records
  )
  set_result(
    "DUP-004",
    result_for_findings("DUP-004", nrow(dup004$findings) > 0),
    cgm_shift_missingness_status_text("DUP-004", nrow(dup004$findings) > 0, dup004$not_assessed),
    coverage = cgm_shift_missingness_coverage("DUP-004", dup004$not_assessed)
  )
}
if ("COMPLETE-003" %in% selected_rule_ids) {
  complete003_counts <- complete003_stratum_counts(analysis_records, config)
  complete003 <- complete003_findings_from_counts(complete003_counts$counts, config)
  add_issues(
    "COMPLETE-003",
    complete003$findings,
    CGM_SHIFT_MISSINGNESS_REASONS[["COMPLETE-003"]],
    scope = "participant_or_dataset",
    original_value = complete003$findings$original_value,
    affected_record_count = complete003$findings$group_records
  )
  set_result(
    "COMPLETE-003",
    complete003_result_status(nrow(complete003$findings) > 0, complete003_counts$assessed),
    cgm_shift_missingness_status_text(
      "COMPLETE-003", nrow(complete003$findings) > 0, complete003_counts$not_assessed,
      complete003_counts$assessed
    ),
    coverage = cgm_shift_missingness_coverage(
      "COMPLETE-003", complete003_counts$not_assessed, complete003_counts$assessed
    )
  )
}

temporal <- audit[
  !invalid_patient & !invalid_timestamp,
  .(patient_id, timestamp, source_record_index)
]
setorder(temporal, patient_id, timestamp, source_record_index)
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

gap_findings <- interval_profile[
  is.finite(gaps_over_device_threshold) & gaps_over_device_threshold > 0
]
if (device_rule_enabled(device_profile, "COMPLETE-001") && nrow(gap_findings)) {
  add_issues(
    "COMPLETE-001",
    gap_findings,
    paste0(
      "At least one adjacent interval exceeds the device-profile threshold of ",
      device_acquisition$gap_threshold_minutes, " minutes."
    ),
    scope = "participant_session",
    original_value = paste0(
      "gaps=", gap_findings$gaps_over_device_threshold,
      "; max_minutes=", round(gap_findings$maximum_gap_minutes, 3)
    ),
    affected_record_count = gap_findings$gaps_over_device_threshold
  )
}
if (device_rule_enabled(device_profile, "COMPLETE-001")) {
  set_result(
    "COMPLETE-001",
    if (nrow(gap_findings)) "warning" else "passed",
    if (nrow(gap_findings)) {
      paste0("Participants with gaps over ", device_acquisition$gap_threshold_minutes, " minutes were detected.")
    } else paste0("No adjacent interval exceeded ", device_acquisition$gap_threshold_minutes, " minutes.")
  )
} else {
  set_result(
    "COMPLETE-001",
    "skipped",
    paste0("Device profile `", device_profile$id, "` does not authorize cadence-based gap interpretation."),
    coverage = "not_executed"
  )
}

source(file.path(analysis_root, "R", "cgm_coverage_checks.R"))
complete002_declared_window <- complete002_window(dataset_profile)
complete002_interval <- suppressWarnings(as.numeric(
  device_acquisition$nominal_interval_minutes %||% NA_real_
))
complete002_threshold <- as.numeric(
  rule_by_id[["COMPLETE-002"]]$parameters$primary_minimum_coverage_pct %||% 70
)
if (is.null(complete002_declared_window)) {
  set_result(
    "COMPLETE-002",
    "skipped",
    "Coverage requires a declared analysis window; none was supplied, so no denominator was invented.",
    coverage = "not_executed"
  )
} else if (length(complete002_interval) != 1L || !is.finite(complete002_interval) ||
           complete002_interval <= 0) {
  set_result(
    "COMPLETE-002",
    "skipped",
    paste0("Device profile `", device_profile$id, "` declares no nominal interval, so the expected number of readings is unknown."),
    coverage = "not_executed"
  )
} else {
  window_coverage <- compute_window_coverage(
    temporal, complete002_declared_window$days, complete002_interval
  )
  low_coverage <- window_coverage[coverage_pct < complete002_threshold]
  add_issues(
    "COMPLETE-002",
    low_coverage,
    paste0(
      COMPLETE002_REASON_PREFIX, complete002_threshold, "% (",
      complete002_declared_window$days, " days from the first reading); reported only, no record is excluded."
    ),
    scope = "participant_window",
    original_value = complete002_original_value(low_coverage),
    affected_record_count = low_coverage$records_in_window
  )
  set_result(
    "COMPLETE-002",
    if (nrow(low_coverage)) "warning" else "passed",
    paste0(
      nrow(low_coverage), " of ", nrow(window_coverage),
      " participants have under ", complete002_threshold, "% of the expected readings in the first ",
      complete002_declared_window$days, " days from their first reading."
    )
  )
}

regularity_threshold <- profile_definition$metric_estimand$minimum_pct_intervals_within_device_regularity %||% 99
irregular_findings <- interval_profile[
  is.finite(pct_intervals_within_regularity) &
    pct_intervals_within_regularity < regularity_threshold
]
if (device_rule_enabled(device_profile, "ANALYSIS-003") && nrow(irregular_findings)) {
  add_issues(
    "ANALYSIS-003",
    irregular_findings,
    paste0(
      "Interval regularity is below the profile threshold of ",
      regularity_threshold,
      "% within ", device_acquisition$regularity_upper_minutes, " minutes."
    ),
    scope = "participant_window",
    original_value = irregular_findings$pct_intervals_within_regularity,
    affected_record_count = irregular_findings$n_records_with_valid_time
  )
}
if (device_rule_enabled(device_profile, "ANALYSIS-003")) {
  set_result(
    "ANALYSIS-003",
    if (nrow(irregular_findings)) "warning" else "passed",
    if (nrow(irregular_findings)) "Some participants require timing-aware metric sensitivity; this audit does not calculate alternate metric estimands." else "All participants with calculable intervals meet the device-profile regularity threshold; this audit does not calculate alternate metric estimands.",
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
  "The runner is audit-only and writes to a new run directory; broader storage immutability controls were not inspected.",
  coverage = "partial"
)
set_result(
  "PROV-002",
  "passed",
  "The runner records configuration versions, checksums, inputs, outputs, and a unique run identifier; external repository history was not inspected.",
  coverage = "partial"
)

issues <- if (length(issue_tables)) {
  rbindlist(issue_tables, use.names = TRUE, fill = TRUE)
} else {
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
if (nrow(issues)) {
  setorder(issues, rule_id, patient_id, timestamp, source_record_id)
  issues[, issue_id := sprintf(
    "%s-%08d",
    gsub("[^A-Za-z0-9]", "", rule_id),
    seq_len(.N)
  ), by = rule_id]
  status_map <- summary_rows[, .(rule_id, rule_result_status = result_status)]
  issues <- merge(issues, status_map, by = "rule_id", all.x = TRUE)
  issues[, result_status := rule_result_status]
  issues[, rule_result_status := NULL]
  setcolorder(issues, c(
    "issue_id", "rule_id", "scope", "action", "action_applied",
    "action_note", "result_status",
    "checklist_version", "processing_run_id", "pipeline_version"
  ))
}

valid_patient_count <- uniqueN(audit[!invalid_patient, patient_id])
if (nrow(issues)) {
  issue_summary <- issues[, .(
    finding_count = .N,
    affected_records = sum(affected_record_count, na.rm = TRUE),
    affected_participants = uniqueN(patient_id[!is.na(patient_id) & nzchar(patient_id)])
  ), by = rule_id]
  summary_measure_columns <- c(
    "finding_count", "affected_records", "affected_record_pct",
    "affected_participants", "affected_participant_pct"
  )
  summary_rows <- merge(
    summary_rows[, setdiff(names(summary_rows), summary_measure_columns), with = FALSE],
    issue_summary,
    by = "rule_id",
    all.x = TRUE
  )
  summary_rows[is.na(finding_count), `:=`(
    finding_count = 0L,
    affected_records = 0,
    affected_participants = 0L
  )]
  summary_rows[, `:=`(
    affected_record_pct = if (row_count > 0) {
      100 * affected_records / row_count
    } else NA_real_,
    affected_participant_pct = if (valid_patient_count > 0) {
      100 * affected_participants / valid_patient_count
    } else NA_real_
  )]
}
summary_rows <- summary_rows[match(selected_rule_ids, rule_id)]

status_counts <- summary_rows[, .N, by = result_status]
coverage_counts <- summary_rows[, .N, by = execution_coverage]
quality_status <- if (any(summary_rows$result_status == "failed")) {
  "review_required_before_analysis"
} else if (any(summary_rows$result_status == "warning")) {
  "usable_only_with_documented_review"
} else if (any(summary_rows$execution_coverage != "full")) {
  "executed_checks_passed_with_scope_limits"
} else {
  "passed"
}

write_parquet(
  issues,
  file.path(output_directory, "quality_issues.parquet"),
  compression = config$outputs$compression
)
write_parquet(
  interval_profile,
  file.path(output_directory, "participant_interval_profile.parquet"),
  compression = config$outputs$compression
)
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
  project = dataset_profile$project,
  input_path = input_path,
  input_files = length(input_files),
  rows = row_count,
  valid_participants = valid_patient_count,
  first_valid_timestamp = if (any(!invalid_timestamp)) {
    format(min(parsed_timestamp, na.rm = TRUE), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  } else NA_character_,
  last_valid_timestamp = if (any(!invalid_timestamp)) {
    format(max(parsed_timestamp, na.rm = TRUE), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  } else NA_character_,
  declared_glucose_unit = dataset_profile$glucose_unit,
  declared_timezone = timezone,
  timestamp_semantics = dataset_profile$time$timestamp_semantics,
  device_profile_id = device_profile$id,
  device_verification_status = device_profile$verification_status,
  selected_profile = dataset_profile$profile,
  mode = dataset_profile$mode,
  quality_status = quality_status
), file.path(output_directory, "dataset_summary.csv"))

manifest <- list(
  run_id = run_id,
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  status = quality_status,
  mode = "audit_only",
  raw_input_modified = FALSE,
  project = dataset_profile$project,
  selected_profile = dataset_profile$profile,
  device = device_profile_manifest(device_profile),
  input = list(
    path = input_path,
    parquet_files = length(input_files),
    file_manifest = "input_file_manifest.csv",
    rows = row_count,
    valid_participants = valid_patient_count,
    maximum_rows_in_memory = max_rows_in_memory
  ),
  time = dataset_profile$time,
  glucose_unit = dataset_profile$glucose_unit,
  versions = list(
    analysis_configuration = config$project$version,
    checklist = checklist$checklist$version,
    data_contract = contract$contract$version,
    profile_catalog = profiles$profile_catalog$version,
    device_profile_registry = device_registry$device_profile_registry$version,
    audit_runner = "0.2.0"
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
    issue_rows = nrow(issues),
    rules_with_findings = uniqueN(issues$rule_id),
    affected_record_count_sum = sum(issues$affected_record_count, na.rm = TRUE)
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
    "participant_interval_profile.parquet",
    "quality_issues.parquet",
    "quality_summary.csv",
    "unexecuted_rules.csv",
    "scope_limited_rules.csv",
    "quality_report.md",
    "run_manifest.yaml"
  ),
  limitations = list(
    "This version collects mapped columns into memory and refuses inputs above the declared safety limit; it never silently samples.",
    "Rules without handlers are reported as skipped, not passed.",
    "The issue-log action field is the configured default response; action_applied is false for every audit-only finding.",
    "Rules requiring dual clocks, device sessions, clinical adjudication, paired raw/cleaned data, or release governance are not approximated.",
    "The issue log can contain participant identifiers and must remain under the source dataset's access controls until privacy review is complete.",
    "A governed device profile authorizes only listed audit interpretations; it does not establish device performance or clinical validity."
  )
)

report_lines <- c(
  paste0("# CGM quality audit: ", dataset_profile$project),
  "",
  paste0("**Overall status:** `", quality_status, "`"),
  "",
  "## Dataset and grain",
  "",
  paste0(
    "The input contained ", format(row_count, big.mark = ","),
    " rows from ", format(valid_patient_count, big.mark = ","),
    " valid participant identifiers across ", length(input_files),
    " Parquet file(s). The intended grain is one source CGM observation."
  ),
  "",
  "## Checks performed",
  "",
  paste0(
    "Profile `", dataset_profile$profile, "` selected ",
    length(selected_rule_ids), " rules. Results: ",
    paste(
      paste0(status_counts$result_status, "=", status_counts$N),
      collapse = "; "
    ),
    ". Execution coverage: ",
    paste(
      paste0(coverage_counts$execution_coverage, "=", coverage_counts$N),
      collapse = "; "
    ),
    ". A partial result applies only to the subcheck described in `status_reason`."
  ),
  paste0(
    "Device profile `", device_profile$id, "` has verification status `",
    device_profile$verification_status, "`."
  ),
  "",
  "## Highest-priority findings",
  ""
)
top_findings <- summary_rows[
  finding_count > 0,
  .(rule_id, label, result_status, finding_count, affected_records,
    affected_record_pct)
][order(factor(result_status, levels = c("failed", "warning")),
        -affected_records)]
if (nrow(top_findings)) {
  report_lines <- c(
    report_lines,
    vapply(seq_len(nrow(top_findings)), function(i) {
      row <- top_findings[i]
      paste0(
        "- **", row$rule_id, " - ", row$label, "**: ",
        row$finding_count, " finding(s), representing ",
        format(row$affected_records, big.mark = ","), " affected record(s) (",
        sprintf("%.3f%%", row$affected_record_pct), "); status `",
        row$result_status, "`."
      )
    }, character(1))
  )
} else {
  report_lines <- c(report_lines, "- No selected rule produced a finding.")
}
report_lines <- c(
  report_lines,
  "",
  "## Analytical risks and next actions",
  "",
  "- Review every failed or warning rule before deriving clinical metrics.",
  "- Inspect `unexecuted_rules.csv`; skipped and not-applicable checks were not passed.",
  "- Inspect `scope_limited_rules.csv`; a partial check is not evidence that the entire checklist rule passed.",
  "- Use timing-aware metric sensitivity when ANALYSIS-003 is a warning.",
  "- Preserve the input Parquet files; this audit produced no cleaned dataset.",
  "- Keep the output under the source data's access controls: `PRIVACY-001` is checked outside the audit by `analysis/scripts/preflight_release_privacy.R` and the issue log can contain participant identifiers.",
  "",
  "## Assumptions and open questions",
  "",
  paste0("- Declared glucose unit: `", dataset_profile$glucose_unit, "`."),
  paste0("- Declared timezone: `", timezone, "`."),
  paste0("- Device profile: `", device_profile$id, "`."),
  paste0(
    "- Timestamp semantics: `",
    dataset_profile$time$timestamp_semantics,
    "`."
  ),
  "- Large-cohort production use requires a warehouse or partition adapter; this reference runner refuses to sample silently."
)
writeLines(report_lines, file.path(output_directory, "quality_report.md"))
yaml::write_yaml(manifest, file.path(output_directory, "run_manifest.yaml"))
yaml::write_yaml(
  list(run_id = run_id, output_directory = normalizePath(output_directory)),
  file.path(base_output_directory, "latest_run.yaml")
)

cat("CGM audit completed\n")
cat("Overall status:", quality_status, "\n")
cat("Rows:", row_count, "\n")
cat("Valid participants:", valid_patient_count, "\n")
cat("Issue rows:", nrow(issues), "\n")
cat("Output directory:", normalizePath(output_directory), "\n")
