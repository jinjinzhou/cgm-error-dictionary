#!/usr/bin/env Rscript

# The full governed pipeline (audit -> decision -> cleaning -> verification)
# must work with the partitioned engine, which is the default engine and the
# one the intake generator selects for inputs above one million rows.
#
# Covers:
#   1. With a reviewer's approval, the partitioned engine produces the same cleaned
#      layer and cleaning log as the in-memory engine, with MD5 and with
#      metadata input fingerprints.
#   2. Without approval the partitioned pipeline stops for review (exit 3).
#   3. With metadata fingerprints, an input file changed after the audit is
#      refused by the cleaning engine.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
rscript_binary <- file.path(R.home("bin"), "Rscript")
`%||%` <- function(x, y) if (is.null(x)) y else x
test_root <- file.path(tempdir(), paste0("partitioned-pipeline-test-", Sys.getpid()))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

# Three participants, one exact duplicate (DUP-001) and one unparseable
# timestamp (TIME-001), split over two files.
t0 <- as.POSIXct("2026-05-01", tz = "UTC")
participant <- function(id) data.table(
  person_key = id,
  reading_time = format(t0 + 300 * 0:287, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  glucose_value = as.character(100 + 0:287 %% 50)
)
observations <- rbind(participant("A"), participant("B"), participant("C"))
observations <- rbind(
  observations,
  observations[5],
  data.table(person_key = "B", reading_time = "not-a-time", glucose_value = "120")
)

make_case <- function(name, engine, fingerprint = "md5") {
  directory <- file.path(test_root, name)
  input_directory <- file.path(directory, "input")
  dir.create(input_directory, recursive = TRUE, showWarnings = FALSE)
  write_parquet(observations[1:500], file.path(input_directory, "part1.parquet"))
  write_parquet(observations[501:.N], file.path(input_directory, "part2.parquet"))
  execution <- if (identical(engine, "in_memory")) {
    list(engine = engine, max_rows_in_memory = 1000000,
         protected_output_confirmed = TRUE)
  } else {
    list(engine = engine, batch_size = 300, hash_buckets = 16,
         max_rows_per_bucket = 100000, input_fingerprint = fingerprint,
         keep_staging = FALSE, protected_output_confirmed = TRUE)
  }
  profile <- list(
    project = name,
    input = list(path = "input", format = "parquet"),
    columns = list(patient_id = "person_key", timestamp = "reading_time",
                   glucose = "glucose_value"),
    time = list(timezone = "UTC", timestamp_semantics = "offset_aware_instant"),
    device = list(profile_id = "dexcom_g6_aireadi_v3"),
    glucose_unit = "mg/dL",
    profile = "conservative_cgm_v1",
    mode = "audit_only",
    output_directory = "results",
    execution = execution
  )
  profile_path <- file.path(directory, "dataset_profile.yaml")
  write_yaml(profile, profile_path)
  list(directory = directory, input_directory = input_directory,
       profile_path = profile_path)
}
run_pipeline <- function(case, approve = TRUE) {
  arguments <- c(file.path(analysis_root, "scripts", "audit_decide_clean.R"),
                 case$profile_path)
  if (approve) arguments <- c(arguments, "--approved-by", "deterministic-test-suite")
  output <- suppressWarnings(system2(rscript_binary, shQuote(arguments),
                                     stdout = TRUE, stderr = TRUE))
  attr(output, "status") %||% 0L
}
expect_status <- function(status, expected, label) {
  if (!identical(as.integer(status), as.integer(expected))) {
    stop(label, ": expected exit status ", expected, ", got ", status, call. = FALSE)
  }
}
cleaning_result <- function(case) {
  run <- list.files(file.path(case$directory, "results"), pattern = "^cgm-cleaning-",
                    full.names = TRUE)
  stopifnot(length(run) == 1L)
  cleaned <- as.data.table(read_parquet(file.path(run, "observations_cleaned.parquet")))
  log <- as.data.table(read_parquet(file.path(run, "cleaning_log.parquet")))
  manifest <- read_yaml(file.path(run, "cleaning_manifest.yaml"))
  list(
    cleaned = cleaned[order(patient_id, timestamp), .(patient_id, timestamp, glucose_mg_dl)],
    log = log[, .N, by = .(rule_id, disposition)][order(rule_id, disposition)],
    manifest = manifest
  )
}

cat("Test 1: partitioned and in-memory pipelines clean identically\n")
reference_case <- make_case("in_memory", "in_memory")
expect_status(run_pipeline(reference_case), 0L, "in_memory")
reference <- cleaning_result(reference_case)
stopifnot(
  nrow(reference$cleaned) == nrow(observations) - 2L,
  setequal(reference$log[disposition == "excluded", rule_id], c("DUP-001", "TIME-001"))
)
for (fingerprint in c("md5", "metadata")) {
  case <- make_case(paste0("partitioned_", fingerprint), "partitioned_hash", fingerprint)
  expect_status(run_pipeline(case), 0L, paste("partitioned", fingerprint))
  result <- cleaning_result(case)
  stopifnot(
    isTRUE(all.equal(result$cleaned, reference$cleaned, check.attributes = FALSE)),
    isTRUE(all.equal(result$log, reference$log, check.attributes = FALSE)),
    identical(result$manifest$input$fingerprint_verified_against_audit, fingerprint)
  )
}

cat("Test 2: without approval the partitioned pipeline stops for review\n")
review_case <- make_case("partitioned_review", "partitioned_hash")
expect_status(run_pipeline(review_case, approve = FALSE), 3L, "partitioned review")
stopifnot(!length(list.files(file.path(review_case$directory, "results"),
                             pattern = "^cgm-cleaning-")))

cat("Test 3: a file changed after a metadata-fingerprinted audit is refused\n")
changed_case <- make_case("partitioned_changed", "partitioned_hash", "metadata")
expect_status(run_pipeline(changed_case, approve = FALSE), 3L, "partitioned changed audit")
audit_pointer <- read_yaml(file.path(changed_case$directory, "results", "latest_run.yaml"))
changed_file <- file.path(changed_case$input_directory, "part2.parquet")
write_parquet(observations[501:(.N - 1L)], changed_file)
Sys.setFileTime(changed_file, Sys.time() + 120)
cleaning_output <- suppressWarnings(system2(
  rscript_binary,
  shQuote(c(file.path(analysis_root, "scripts", "run_cgm_cleaning.R"),
            changed_case$profile_path, audit_pointer$output_directory,
            "--approved-by", "deterministic-test-suite")),
  stdout = TRUE, stderr = TRUE
))
stopifnot(
  !identical(attr(cleaning_output, "status") %||% 0L, 0L),
  any(grepl("do not match the audited fingerprints", cleaning_output, fixed = TRUE))
)

cat("All partitioned pipeline tests passed.\n")
