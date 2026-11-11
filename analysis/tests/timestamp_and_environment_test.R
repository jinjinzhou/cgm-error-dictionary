#!/usr/bin/env Rscript

# Tests for timestamp parsing and for portable environment setup.
#
# Covers:
#   1. parse_cgm_timestamps honours "Z" and explicit UTC offsets regardless
#      of the declared dataset timezone, and applies the declared timezone
#      only to wall times without a zone designator.
#   2. A wall time inside a daylight-saving spring-forward gap stays NA
#      (a TIME-001 finding) on every platform instead of being shifted onto
#      the real reading one hour earlier.
#   3. End to end, offset timestamps are no longer excluded as unparseable,
#      a spring-forward gap time is excluded as TIME-001 without creating a
#      duplicate or conflict, and the human-review gate is unchanged: without
#      a reviewer's approval nothing is cleaned.
#   4. Governed configuration files are ASCII so that they load identically
#      in non-UTF-8 locales.
#   5. setup.R installs every non-base package the analysis code loads.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
project_root <- normalizePath(file.path(analysis_root, ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
rscript_binary <- file.path(R.home("bin"), "Rscript")
test_root <- file.path(tempdir(), paste0("timestamp-environment-test-", Sys.getpid()))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)
`%||%` <- function(x, y) if (is.null(x)) y else x

utc_text <- function(x) ifelse(
  is.na(x), NA_character_, format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC")
)

cat("Test 1: zone designators and declared timezone\n")
inputs <- c(
  "2026-03-01T10:00:00Z",
  "2026-03-01 10:00:00Z",
  "2026-03-01T10:00:00.500Z",
  "2026-03-01T10:00:00+00:00",
  "2026-03-01T03:00:00-07:00",
  "2026-03-01T15:30:00+0530",
  "2026-03-01T10:00:00",
  "2026-03-01 10:00:00",
  "2026-3-1 10:0:0",
  "2026-03-01",
  "2026-03-01T10:00:00+25:00",
  "2026-02-30T10:00:00Z",
  "not-a-time",
  "",
  NA
)
expected_utc_declared_utc <- c(
  rep("2026-03-01 10:00:00", 9), "2026-03-01 00:00:00", rep(NA, 5)
)
expected_utc_declared_la <- c(
  rep("2026-03-01 10:00:00", 6), rep("2026-03-01 18:00:00", 3),
  "2026-03-01 08:00:00", rep(NA, 5)
)
stopifnot(
  identical(utc_text(parse_cgm_timestamps(inputs, "UTC")), expected_utc_declared_utc),
  identical(
    utc_text(parse_cgm_timestamps(inputs, "America/Los_Angeles")),
    expected_utc_declared_la
  )
)

cat("Test 2: spring-forward gap stays NA in the declared timezone\n")
gap_inputs <- c(
  "2026-03-08T01:59:59", "2026-03-08T02:30:00", "2026-03-08 02:30:00",
  "2026-3-8 2:30:00", "2026-03-08T03:00:00", "2026-03-08T02:30:00-07:00"
)
stopifnot(
  identical(
    utc_text(parse_cgm_timestamps(gap_inputs, "America/Los_Angeles")),
    c("2026-03-08 09:59:59", NA, NA, NA, "2026-03-08 10:00:00",
      "2026-03-08 09:30:00")
  ),
  # In UTC the same wall time exists and must parse.
  identical(
    utc_text(parse_cgm_timestamps("2026-03-08T02:30:00", "UTC")),
    "2026-03-08 02:30:00"
  )
)

cat("Test 3: end to end through audit, decision and cleaning\n")
run_script <- function(script, arguments) {
  suppressWarnings(system2(
    rscript_binary,
    shQuote(c(file.path(analysis_root, "scripts", script), arguments)),
    stdout = TRUE, stderr = TRUE
  ))
}
status_of <- function(output) attr(output, "status") %||% 0L
expect_status <- function(output, expected) {
  if (!identical(status_of(output), expected)) {
    cat(output, sep = "\n")
    stop("Expected exit status ", expected, ", got ", status_of(output), call. = FALSE)
  }
}

write_fixture <- function(name, data, timezone) {
  directory <- file.path(test_root, name)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  data_path <- file.path(directory, "observations.parquet")
  write_parquet(data, data_path)
  profile <- list(
    project = name,
    input = list(path = "observations.parquet", format = "parquet"),
    columns = list(
      patient_id = "person_key",
      timestamp = "reading_time",
      glucose = "glucose_value"
    ),
    time = list(
      timezone = timezone,
      timestamp_semantics = if (identical(timezone, "UTC")) {
        "offset_aware_instant"
      } else {
        "local_wall_time"
      }
    ),
    device = list(profile_id = "dexcom_g6_aireadi_v3"),
    glucose_unit = "mg/dL",
    profile = "conservative_cgm_v1",
    mode = "audit_only",
    output_directory = "results",
    execution = list(
      engine = "in_memory",
      max_rows_in_memory = 1000000,
      protected_output_confirmed = TRUE
    )
  )
  profile_path <- file.path(directory, "dataset_profile.yaml")
  yaml::write_yaml(profile, profile_path)
  list(directory = directory, data_path = data_path, profile_path = profile_path)
}
latest_summary <- function(fixture) {
  pointer <- yaml::read_yaml(file.path(fixture$directory, "results", "latest_run.yaml"))
  fread(file.path(pointer$output_directory, "quality_summary.csv"))
}
rule_records <- function(summary, rule) {
  value <- summary[rule_id == rule, affected_records]
  if (!length(value) || is.na(value)) 0 else as.numeric(value)
}

# 3a. One participant exported with UTC offsets, one with "Z".
slots <- seq(as.POSIXct("2026-05-01 07:00:00", tz = "UTC"), by = "5 min", length.out = 60)
offset_data <- rbind(
  data.table(
    person_key = "OFF1",
    reading_time = format(slots - 7 * 3600, "%Y-%m-%dT%H:%M:%S-07:00", tz = "UTC"),
    glucose_value = as.character(120 + seq_along(slots) %% 20)
  ),
  data.table(
    person_key = "OFF2",
    reading_time = format(slots, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    glucose_value = as.character(140 + seq_along(slots) %% 20)
  )
)
offset_fixture <- write_fixture("offsets", offset_data, "UTC")
offset_output <- run_script("audit_cgm.R", offset_fixture$profile_path)
expect_status(offset_output, 0L)
offset_summary <- latest_summary(offset_fixture)
stopifnot(
  rule_records(offset_summary, "TIME-001") == 0,
  rule_records(offset_summary, "DUP-001") == 0,
  rule_records(offset_summary, "VALUE-001") == 0
)

# 3b. Local wall times across the 2026-03-08 spring-forward change, plus a
#     reading written at the nonexistent 02:30.
local_slots <- format(
  seq(as.POSIXct("2026-03-08 00:00:00", tz = "America/Los_Angeles"),
      by = "5 min", length.out = 288),
  "%Y-%m-%dT%H:%M:%S", tz = "America/Los_Angeles"
)
gap_data <- data.table(
  person_key = "DST1",
  reading_time = c(local_slots, "2026-03-08T02:30:00"),
  glucose_value = c(as.character(110 + seq_along(local_slots) %% 15), "175")
)
gap_fixture <- write_fixture("spring_gap", gap_data, "America/Los_Angeles")
gap_input_md5 <- unname(tools::md5sum(gap_fixture$data_path))

# Without a reviewer's approval the repository policy (draft) must stop for review.
review_output <- run_script("audit_decide_clean.R", gap_fixture$profile_path)
expect_status(review_output, 3L)
gap_summary <- latest_summary(gap_fixture)
stopifnot(
  rule_records(gap_summary, "TIME-001") == 1,
  rule_records(gap_summary, "DUP-001") == 0,
  rule_records(gap_summary, "VALUE-001") == 0,
  !length(list.files(
    file.path(gap_fixture$directory, "results"), pattern = "^cgm-cleaning-"
  ))
)

# With a reviewer's approval only the gap reading is excluded.
approved_output <- run_script(
  "audit_decide_clean.R",
  c(gap_fixture$profile_path, "--approved-by", "deterministic-test-suite")
)
expect_status(approved_output, 0L)
cleaning_run <- list.files(
  file.path(gap_fixture$directory, "results"), pattern = "^cgm-cleaning-",
  full.names = TRUE
)
stopifnot(length(cleaning_run) == 1L)
cleaning_log <- setDT(read_parquet(file.path(cleaning_run, "cleaning_log.parquet")))
cleaned <- setDT(read_parquet(file.path(cleaning_run, "observations_cleaned.parquet")))
stopifnot(
  nrow(cleaning_log) == 1L,
  identical(cleaning_log$rule_id, "TIME-001"),
  identical(as.character(cleaning_log$original_timestamp), "2026-03-08T02:30:00"),
  nrow(cleaned) == length(local_slots),
  identical(unname(tools::md5sum(gap_fixture$data_path)), gap_input_md5)
)

cat("Test 4: governed configuration files are ASCII\n")
config_files <- c(
  list.files(file.path(analysis_root, "config"), pattern = "\\.ya?ml$", full.names = TRUE),
  list.files(file.path(analysis_root, "config", "schemas"), pattern = "\\.json$",
             full.names = TRUE)
)
non_ascii <- config_files[vapply(config_files, function(path) {
  bytes <- readBin(path, "raw", file.info(path)$size)
  any(as.integer(bytes) > 127L)
}, logical(1))]
if (length(non_ascii)) {
  stop("Non-ASCII characters in: ", paste(basename(non_ascii), collapse = ", "))
}

cat("Test 5: setup.R covers every package the analysis code loads\n")
setup_text <- paste(readLines(file.path(project_root, "setup.R")), collapse = "\n")
required_block <- regmatches(
  setup_text, regexpr("required_packages <- c\\([^)]*\\)", setup_text)
)
declared <- regmatches(required_block, gregexpr('"[A-Za-z0-9.]+"', required_block))[[1]]
declared <- gsub('"', "", declared)
code_files <- c(
  list.files(file.path(analysis_root, "R"), pattern = "\\.R$", full.names = TRUE),
  list.files(file.path(analysis_root, "scripts"), pattern = "\\.R$", full.names = TRUE)
)
code_text <- unlist(lapply(code_files, readLines, warn = FALSE))
code_text <- sub("#.*$", "", code_text)
used <- unique(c(
  sub("^.*library\\(([A-Za-z0-9.]+)\\).*$", "\\1",
      grep("library\\([A-Za-z0-9.]+\\)", code_text, value = TRUE)),
  unlist(regmatches(code_text, gregexpr("[A-Za-z][A-Za-z0-9.]*(?=::)", code_text,
                                        perl = TRUE)))
))
base_packages <- rownames(installed.packages(priority = "base"))
missing <- setdiff(setdiff(used, base_packages), declared)
if (length(missing)) {
  stop("setup.R does not install: ", paste(sort(missing), collapse = ", "))
}

cat("All timestamp and environment tests passed.\n")
