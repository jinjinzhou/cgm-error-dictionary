#!/usr/bin/env Rscript

# Deterministic intake-to-profile generator. The synthetic example's
# 02_generate_profile_from_intake.R runs this script on its own intake.
#
# Reads a plain-language analyst intake CSV plus PARQUET FOOTERS ONLY —
# column names, arrow types, and row counts. No glucose values and no
# participant identifiers are read. This matches the environment where the
# analyst can see only the schema and footer of the data.
#
# Usage:
#   Rscript analysis/scripts/generate_profile_from_intake.R INTAKE.csv [OUTPUT_DIR]
#
# OUTPUT_DIR defaults to the intake file's directory. Writes:
#   dataset_profile.generated.yaml   input for audit_decide_clean.R; its
#                                    input and output paths are recorded
#                                    relative to the profile itself, so the
#                                    project folder can be renamed or copied
#   intake_review.generated.yaml     what was confirmed by the analyst versus
#                                    observed from footers versus selected
#                                    automatically; review it before running
#   schema_inventory.generated.csv   every observed column with its arrow
#                                    type, suggested role, and confirmed role
#   intake_mapping_errors.generated.csv  written only when a confirmed column
#                                    is absent; the generator then stops
#
# The intake CSV has columns field,question,answer,why_needed; the required
# fields are those in examples/synthetic_setup/analyst_intake.csv. The device
# answer (`source_template`) accepts either a documented plain-language
# option or a governed profile id from config/device_profiles.yaml. Never
# guess: `Generic / device not yet verified` maps to `unverified`.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
# R can encode spaces in the --file entry as ~+~. Prefer a literal existing
# path, then decode only when necessary; ordinary CLI arguments are unchanged.
if (!file.exists(script_path)) {
  script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
}
script_path <- normalizePath(script_path, mustWork = TRUE)
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
project_root <- normalizePath(file.path(analysis_root, ".."))
source(file.path(analysis_root, "R", "project_paths.R"))

arguments <- commandArgs(trailingOnly = TRUE)
if (!length(arguments)) {
  stop(
    "Usage: Rscript generate_profile_from_intake.R INTAKE.csv [OUTPUT_DIR]",
    call. = FALSE
  )
}
intake_path <- normalizePath(arguments[[1]], mustWork = TRUE)
output_dir <- if (length(arguments) >= 2L) {
  path.expand(arguments[[2]])
} else {
  dirname(intake_path)
}
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
# Normalize after creation so a new relative OUTPUT_DIR has an absolute
# anchor when input/output answers are re-expressed relative to the profile.
output_dir <- normalizePath(output_dir, mustWork = TRUE)

intake <- fread(intake_path, colClasses = "character", na.strings = NULL)
required_intake_columns <- c("field", "question", "answer", "why_needed")
if (!identical(names(intake), required_intake_columns)) {
  stop(
    "Intake columns must be field, question, answer, and why_needed.",
    call. = FALSE
  )
}
if (anyDuplicated(intake$field)) {
  stop("Every intake field must appear exactly once.", call. = FALSE)
}
answers <- setNames(trimws(intake$answer), intake$field)
required <- c(
  "project_name", "input_path", "patient_id_column", "timestamp_column",
  "glucose_column", "timezone", "timestamp_semantics", "source_template",
  "glucose_unit", "output_directory", "protected_output_confirmed"
)
missing <- required[!required %in% names(answers) | !nzchar(answers[required])]
if (length(missing)) {
  stop("Missing intake answers: ", paste(missing, collapse = ", "), call. = FALSE)
}

# Device resolution: a governed profile id directly, or a documented
# plain-language option. Anything else fails with the valid choices listed.
device_registry <- yaml::read_yaml(
  file.path(analysis_root, "config", "device_profiles.yaml")
)
governed_ids <- names(device_registry$profiles)
source_template_map <- c(
  "Generic / device not yet verified" = "unverified",
  "Synthetic training fixture modeled on AI-READI v3 / Dexcom G6" =
    "dexcom_g6_aireadi_v3",
  "AI-READI v3 / Dexcom G6" = "dexcom_g6_aireadi_v3",
  "Dexcom API v3 US / G6" = "dexcom_g6_api_v3_us",
  "Dexcom API v3 US / G7 10-day" = "dexcom_g7_10day_api_v3_us"
)
source_template <- unname(answers[["source_template"]])
device_profile_id <- if (source_template %in% governed_ids) {
  source_template
} else if (source_template %in% names(source_template_map)) {
  unname(source_template_map[[source_template]])
} else {
  stop(
    "Unknown source template `", source_template, "`. Use a governed profile ",
    "id (", paste(governed_ids, collapse = ", "), "), a documented option (",
    paste(names(source_template_map), collapse = "; "),
    "), or `Generic / device not yet verified`.",
    call. = FALSE
  )
}

parse_yes_no <- function(value, field) {
  normalized <- tolower(trimws(value))
  if (!normalized %in% c("yes", "no")) {
    stop(field, " must be answered yes or no.", call. = FALSE)
  }
  identical(normalized, "yes")
}
protected_output_confirmed <- parse_yes_no(
  answers[["protected_output_confirmed"]],
  "protected_output_confirmed"
)

columns <- list(
  patient_id = unname(answers[["patient_id_column"]]),
  timestamp = unname(answers[["timestamp_column"]]),
  glucose = unname(answers[["glucose_column"]])
)
optional_mapping <- c(
  glucose_original = "glucose_original_column",
  glucose_censor = "glucose_censor_column",
  system_time = "system_time_column"
)
for (canonical_name in names(optional_mapping)) {
  intake_name <- optional_mapping[[canonical_name]]
  if (intake_name %in% names(answers) && nzchar(answers[[intake_name]])) {
    columns[[canonical_name]] <- unname(answers[[intake_name]])
  }
}

input_path_answer <- unname(answers[["input_path"]])
is_absolute <- grepl("^(/|[A-Za-z]:[/\\\\])", input_path_answer)
input_path <- if (is_absolute) {
  normalizePath(input_path_answer, mustWork = TRUE)
} else {
  normalizePath(file.path(dirname(intake_path), input_path_answer), mustWork = TRUE)
}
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

# Footer inventory: schema and row counts only; no values are read.
schema_results <- lapply(input_files, function(path) {
  reader <- ParquetFileReader$create(path)
  schema <- reader$GetSchema()
  list(
    source_file = normalizePath(path),
    parquet_rows = as.numeric(reader$num_rows),
    schema_text = schema$ToString(),
    columns = names(schema),
    types = vapply(
      schema$fields,
      function(field) field$type$ToString(),
      character(1)
    )
  )
})
footer_inventory <- rbindlist(lapply(schema_results, function(result) {
  data.table(
    source_file = result$source_file,
    parquet_rows = result$parquet_rows,
    schema_text = result$schema_text,
    available_columns = paste(result$columns, collapse = ";")
  )
}))
available_by_file <- lapply(schema_results, `[[`, "columns")
all_mapped_columns <- unlist(columns, use.names = FALSE)
missing_mappings <- rbindlist(lapply(seq_along(input_files), function(index) {
  missing_columns <- setdiff(all_mapped_columns, available_by_file[[index]])
  if (!length(missing_columns)) return(NULL)
  data.table(
    source_file = input_files[[index]],
    missing_columns = paste(missing_columns, collapse = ";")
  )
}), fill = TRUE)
if (nrow(missing_mappings)) {
  fwrite(
    missing_mappings,
    file.path(output_dir, "intake_mapping_errors.generated.csv")
  )
  stop(
    "One or more confirmed column mappings are absent from the Parquet schema. ",
    "See intake_mapping_errors.generated.csv.",
    call. = FALSE
  )
}

total_rows <- sum(footer_inventory$parquet_rows)
schema_variant_count <- uniqueN(footer_inventory$schema_text)
in_memory_row_threshold <- 1000000
engine <- if (total_rows <= in_memory_row_threshold) {
  "in_memory"
} else {
  "partitioned_hash"
}
execution <- if (identical(engine, "in_memory")) {
  list(
    engine = engine,
    max_rows_in_memory = in_memory_row_threshold,
    protected_output_confirmed = protected_output_confirmed
  )
} else {
  list(
    engine = engine,
    batch_size = 500000,
    max_rows_per_bucket = 5000000,
    input_fingerprint = "metadata",
    keep_staging = FALSE,
    protected_output_confirmed = protected_output_confirmed,
    staging_storage_multiplier = 3,
    output_storage_multiplier = 1
  )
}

# The profile may be written to a different directory than the intake file,
# so intake-relative answers are resolved against the intake here and then
# re-expressed relative to the profile itself. A relative path in a profile
# is read against the profile's own location (resolve_config_path() in
# R/cgm_workflow.R), so the project folder can be renamed, moved, or copied
# to another computer without rewriting the generated profile. An answer the
# analyst gave as an absolute path stays absolute; that is a stated intent,
# not an accident of where the project sits. The original answers stay
# recorded in the intake review for provenance.
output_directory_answer <- unname(answers[["output_directory"]])
output_directory_is_absolute <- grepl(
  "^(/|[A-Za-z]:[/\\\\])", output_directory_answer
)
resolved_output_directory <- if (output_directory_is_absolute) {
  output_directory_answer
} else {
  normalizePath(
    file.path(dirname(intake_path), output_directory_answer),
    mustWork = FALSE
  )
}
# An input folder that holds the results folder would read the audit's own
# Parquet outputs as data on the next run (the approval rerun, for example).
if (dir.exists(input_path)) {
  output_resolved <- normalizePath(path.expand(resolved_output_directory), mustWork = FALSE)
  if (identical(output_resolved, input_path) ||
      startsWith(output_resolved, paste0(input_path, .Platform$file.sep))) {
    stop(
      "input_path is a folder that contains output_directory, so results ",
      "would be read as data on the next run. Give the data file itself ",
      "(for example cgm.parquet), or a folder that holds only the data.",
      call. = FALSE
    )
  }
}
recorded_input_path <- if (is_absolute) {
  input_path
} else {
  relative_recorded_path(input_path, output_dir)
}
recorded_output_directory <- if (output_directory_is_absolute) {
  resolved_output_directory
} else {
  relative_recorded_path(resolved_output_directory, output_dir)
}
profile <- list(
  project = unname(answers[["project_name"]]),
  input = list(
    path = recorded_input_path,
    format = "parquet"
  ),
  columns = columns,
  time = list(
    timezone = unname(answers[["timezone"]]),
    timestamp_semantics = unname(answers[["timestamp_semantics"]])
  ),
  device = list(profile_id = device_profile_id),
  glucose_unit = unname(answers[["glucose_unit"]]),
  profile = "conservative_cgm_v1",
  mode = "audit_only",
  output_directory = recorded_output_directory,
  execution = execution
)
profile_path <- file.path(output_dir, "dataset_profile.generated.yaml")
write_yaml(profile, profile_path)

review <- list(
  status = "ready_for_analyst_confirmation",
  source_values_read = FALSE,
  participant_identifiers_read = FALSE,
  inventory_method = "Parquet footers and schema only",
  analyst_confirmed = list(
    project_name = unname(answers[["project_name"]]),
    input_path_answer = input_path_answer,
    input_path_resolved = project_relative_path(input_path, project_root),
    output_directory_answer = output_directory_answer,
    output_directory_resolved = project_relative_path(
      resolved_output_directory, project_root
    ),
    column_mappings = columns,
    glucose_unit = unname(answers[["glucose_unit"]]),
    timezone = unname(answers[["timezone"]]),
    timestamp_semantics = unname(answers[["timestamp_semantics"]]),
    source_template = source_template,
    protected_output_confirmed = protected_output_confirmed
  ),
  automatically_observed = list(
    parquet_files = length(input_files),
    parquet_rows = total_rows,
    schema_variants = schema_variant_count,
    available_columns = as.list(sort(unique(unlist(available_by_file))))
  ),
  automatically_selected = list(
    quality_profile = "conservative_cgm_v1",
    execution_engine = engine,
    in_memory_row_threshold = in_memory_row_threshold,
    device_profile_id = device_profile_id,
    mode = "audit_only"
  ),
  generated_profile = basename(profile_path),
  next_step = paste(
    "After confirming the mappings and semantics above, run this from the",
    "project folder:",
    "Rscript analysis/scripts/audit_decide_clean.R",
    shQuote(project_relative_path(profile_path, project_root))
  ),
  review_warning = paste(
    "Automatic schema checks confirm that columns exist; they do not confirm",
    "that the analyst assigned the correct meaning to each column."
  )
)
write_yaml(review, file.path(output_dir, "intake_review.generated.yaml"))

suggest_role <- function(column_name) {
  normalized <- tolower(gsub("[^a-z0-9]", "", column_name))
  if (grepl("(glucose|value).*(censor|status)|(censor|status).*(glucose|value)", normalized)) {
    return("glucose_censor")
  }
  if (grepl("(glucose|value).*(original|raw)|(original|raw).*(glucose|value)", normalized)) {
    return("glucose_original")
  }
  if (grepl("(patient|participant|person|subject).*(id|key)|(id|key).*(patient|participant|person|subject)", normalized)) {
    return("patient_id")
  }
  if (grepl("timestamp|readingtime|displaytime|datetime|observationtime", normalized)) {
    return("timestamp")
  }
  if (grepl("glucose|sgv|egv", normalized)) return("glucose")
  ""
}
confirmed_by_source <- stats::setNames(names(columns), unlist(columns))
schema_column_inventory <- rbindlist(lapply(schema_results, function(result) {
  data.table(
    source_file = basename(result$source_file),
    parquet_rows = result$parquet_rows,
    schema_variant = match(result$schema_text, unique(footer_inventory$schema_text)),
    column_name = result$columns,
    arrow_type = result$types,
    suggested_role = vapply(result$columns, suggest_role, character(1)),
    analyst_confirmed_role = vapply(result$columns, function(column_name) {
      confirmed <- unname(confirmed_by_source[column_name])
      if (length(confirmed) == 1L && !is.na(confirmed)) confirmed else ""
    }, character(1))
  )
}))
fwrite(
  schema_column_inventory,
  file.path(output_dir, "schema_inventory.generated.csv")
)

cat("Generated dataset profile:", profile_path, "\n")
cat("Intake review:", file.path(output_dir, "intake_review.generated.yaml"), "\n")
cat("Schema inventory:", file.path(output_dir, "schema_inventory.generated.csv"), "\n")
cat("Parquet files inspected:", length(input_files), "\n")
cat("Footer row count:", total_rows, "\n")
cat("Automatically selected engine:", engine, "\n")
cat("No glucose values or participant identifiers were read.\n")
