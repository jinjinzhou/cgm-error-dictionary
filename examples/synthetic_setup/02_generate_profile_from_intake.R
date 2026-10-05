#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
example_dir <- dirname(script_path)
arguments <- commandArgs(trailingOnly = TRUE)
intake_path <- if (length(arguments)) {
  normalizePath(arguments[[1]], mustWork = TRUE)
} else {
  file.path(example_dir, "analyst_intake.csv")
}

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

source_template_map <- c(
  "Generic / device not yet verified" = "unverified",
  "Synthetic training fixture modeled on AI-READI v3 / Dexcom G6" =
    "dexcom_g6_aireadi_v3",
  "AI-READI v3 / Dexcom G6" = "dexcom_g6_aireadi_v3",
  "Dexcom API v3 US / G6" = "dexcom_g6_api_v3_us",
  "Dexcom API v3 US / G7 10-day" = "dexcom_g7_10day_api_v3_us"
)
source_template <- unname(answers[["source_template"]])
if (!source_template %in% names(source_template_map)) {
  stop(
    "Unknown source template. Use a documented option or `Generic / device not yet verified`.",
    call. = FALSE
  )
}
device_profile_id <- unname(source_template_map[[source_template]])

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
input_path <- if (grepl("^/", input_path_answer)) {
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
required_source_columns <- unlist(columns[c("patient_id", "timestamp", "glucose")])
optional_source_columns <- unlist(columns[setdiff(names(columns), c(
  "patient_id", "timestamp", "glucose"
))])
all_mapped_columns <- c(required_source_columns, optional_source_columns)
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
    file.path(example_dir, "intake_mapping_errors.generated.csv")
  )
  stop(
    "One or more confirmed column mappings are absent from the Parquet schema.",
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

profile <- list(
  project = unname(answers[["project_name"]]),
  input = list(
    path = unname(answers[["input_path"]]),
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
  output_directory = unname(answers[["output_directory"]]),
  execution = execution
)

output_path <- file.path(example_dir, "dataset_profile.generated.yaml")
write_yaml(profile, output_path)

review <- list(
  status = "ready_for_analyst_confirmation",
  source_values_read = FALSE,
  participant_identifiers_read = FALSE,
  inventory_method = "Parquet footers and schema only",
  analyst_confirmed = list(
    project_name = unname(answers[["project_name"]]),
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
  generated_profile = basename(output_path),
  review_warning = paste(
    "Automatic schema checks confirm that columns exist; they do not confirm",
    "that the analyst assigned the correct meaning to each column."
  )
)
write_yaml(review, file.path(example_dir, "intake_review.generated.yaml"))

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
  file.path(example_dir, "schema_inventory.generated.csv")
)
cat("Generated dataset profile:", output_path, "\n")
cat("Parquet files inspected:", length(input_files), "\n")
cat("Footer row count:", total_rows, "\n")
cat("Automatically selected engine:", engine, "\n")
