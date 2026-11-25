#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
project_root <- normalizePath(file.path(analysis_root, ".."))
# The general generator. The synthetic example's 02_generate_profile_from_intake.R
# only calls it.
generator_source <- file.path(
  analysis_root,
  "scripts",
  "generate_profile_from_intake.R"
)
stopifnot(file.exists(generator_source))

make_intake <- function(root, glucose_column = "glucose_value") {
  rows <- list(
    c("project_name", "What short name should identify this audit?", "test", "name"),
    c("input_path", "Which Parquet input?", "data/input.parquet", "path"),
    c("patient_id_column", "Which participant column?", "person_key", "mapping"),
    c("timestamp_column", "Which timestamp column?", "reading_time_utc", "mapping"),
    c("glucose_column", "Which glucose column?", glucose_column, "mapping"),
    c("glucose_original_column", "Which original column?", "glucose_original", "mapping"),
    c("glucose_censor_column", "Which censor column?", "glucose_censor", "mapping"),
    c("glucose_unit", "Which unit?", "mg/dL", "unit"),
    c("timezone", "Which timezone?", "UTC", "time"),
    c("timestamp_semantics", "What timestamp meaning?", "offset_aware_instant", "time"),
    c("source_template", "Which source?", "Generic / device not yet verified", "source"),
    c("output_directory", "Which output?", "results", "output"),
    c("protected_output_confirmed", "Is output approved?", "yes", "governance")
  )
  intake <- as.data.table(do.call(rbind, rows))
  setnames(intake, c("field", "question", "answer", "why_needed"))
  fwrite(intake, file.path(root, "analyst_intake.csv"))
}

make_fixture <- function(n_rows, glucose_column = "glucose_value") {
  root <- tempfile("analyst-intake-test-")
  dir.create(root, recursive = TRUE)
  dir.create(file.path(root, "data"))
  make_intake(root, glucose_column)
  fixture <- data.frame(
    person_key = rep.int(1L, n_rows),
    reading_time_utc = rep.int(1L, n_rows),
    glucose_value = rep.int(100L, n_rows),
    glucose_original = rep.int(100L, n_rows),
    glucose_censor = rep(FALSE, n_rows)
  )
  write_parquet(fixture, file.path(root, "data", "input.parquet"))
  root
}

run_generator <- function(root) {
  output <- system2(
    file.path(R.home("bin"), "Rscript"),
    shQuote(c(generator_source, file.path(root, "analyst_intake.csv"))),
    stdout = TRUE,
    stderr = TRUE
  )
  list(output = output, status = attr(output, "status") %||% 0L)
}

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x

small_root <- make_fixture(10L)
small_status <- run_generator(small_root)
stopifnot(small_status$status == 0L)
small_profile <- read_yaml(file.path(small_root, "dataset_profile.generated.yaml"))
small_review <- read_yaml(file.path(small_root, "intake_review.generated.yaml"))
small_schema <- fread(file.path(small_root, "schema_inventory.generated.csv"))
stopifnot(
  identical(small_profile$execution$engine, "in_memory"),
  identical(small_profile$profile, "conservative_cgm_v1"),
  identical(small_profile$device$profile_id, "unverified"),
  small_review$automatically_observed$parquet_rows == 10,
  all(small_schema$suggested_role == small_schema$analyst_confirmed_role)
)

large_root <- make_fixture(1000001L)
large_status <- run_generator(large_root)
stopifnot(large_status$status == 0L)
large_profile <- read_yaml(file.path(large_root, "dataset_profile.generated.yaml"))
stopifnot(
  identical(large_profile$execution$engine, "partitioned_hash"),
  identical(large_profile$execution$protected_output_confirmed, TRUE),
  identical(large_profile$execution$keep_staging, FALSE)
)

invalid_root <- make_fixture(10L, glucose_column = "not_a_real_column")
invalid_status <- run_generator(invalid_root)
stopifnot(
  invalid_status$status != 0L,
  file.exists(file.path(invalid_root, "intake_mapping_errors.generated.csv")),
  any(grepl("confirmed column mappings are absent", invalid_status$output))
)

message("Analyst intake generation tests passed.")
