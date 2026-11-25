#!/usr/bin/env Rscript

# PROV-003: repeat runs on identical inputs give identical results.
#
# Covers:
#   1. Two in-memory audits of the same file are identical apart from run
#      identifiers and times.
#   2. Two partitioned audits of the same three files are identical.
#   3. Two approved audit-decide-clean pipelines give identical decisions,
#      cleaned layers and cleaning logs.
#   4. The comparison is not vacuous: an audit of an input with one changed
#      reading is reported as different, and check_idempotence.R exits 1.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_idempotence.R"))
rscript_binary <- file.path(R.home("bin"), "Rscript")
`%||%` <- function(x, y) if (is.null(x)) y else x
test_root <- Sys.getenv("IDEMPOTENCE_TEST_ROOT", file.path(tempdir(), paste0("idempotence-test-", Sys.getpid())))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

t0 <- as.POSIXct("2026-05-01", tz = "UTC")
participant <- function(id, shift) data.table(
  person_key = id,
  reading_time = format(t0 + 300 * 0:575, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  glucose_value = as.character(round(130 + 40 * sin((0:575 + shift) / 30)))
)
observations <- rbind(participant("A", 0), participant("B", 50), participant("C", 90))
observations <- rbind(
  observations,
  observations[c(10, 700)],                                        # DUP-001
  data.table(person_key = "B", reading_time = "not-a-time", glucose_value = "120"),
  data.table(person_key = "C", reading_time = observations[1300, reading_time],
             glucose_value = "999")                                 # VALUE-004 + VALUE-001
)

make_case <- function(name, engine, data = observations, files = 1L) {
  directory <- file.path(test_root, name)
  input_directory <- file.path(directory, "input")
  dir.create(input_directory, recursive = TRUE, showWarnings = FALSE)
  split_rows <- split(seq_len(nrow(data)), ceiling(seq_len(nrow(data)) * files / nrow(data)))
  for (i in seq_along(split_rows)) {
    write_parquet(data[split_rows[[i]]], file.path(input_directory, sprintf("part-%d.parquet", i)))
  }
  execution <- if (identical(engine, "in_memory")) {
    list(engine = engine, max_rows_in_memory = 1000000, protected_output_confirmed = TRUE)
  } else {
    list(engine = engine, batch_size = 400, hash_buckets = 16,
         max_rows_per_bucket = 100000, input_fingerprint = "md5",
         keep_staging = FALSE, protected_output_confirmed = TRUE)
  }
  profile <- list(
    project = "idempotence",
    input = list(path = "input", format = "parquet"),
    columns = list(patient_id = "person_key", timestamp = "reading_time",
                   glucose = "glucose_value"),
    time = list(timezone = "UTC", timestamp_semantics = "offset_aware_instant"),
    device = list(profile_id = "dexcom_g6_api_v3_us"),
    glucose_unit = "mg/dL",
    profile = "conservative_cgm_v1",
    mode = "audit_only",
    output_directory = "results",
    execution = execution
  )
  profile_path <- file.path(directory, "dataset_profile.yaml")
  write_yaml(profile, profile_path)
  list(directory = directory, profile_path = profile_path)
}
run_script <- function(script, arguments) {
  output <- suppressWarnings(system2(
    rscript_binary,
    shQuote(c(file.path(analysis_root, "scripts", script), arguments)),
    stdout = TRUE, stderr = TRUE
  ))
  list(status = attr(output, "status") %||% 0L, output = output)
}
audit_once <- function(case) {
  result <- run_script("audit_cgm.R", case$profile_path)
  if (!identical(as.integer(result$status), 0L)) {
    cat(result$output, sep = "\n")
    stop("Audit failed", call. = FALSE)
  }
  read_yaml(file.path(case$directory, "results", "latest_run.yaml"))$output_directory
}
expect_identical_runs <- function(run_a, run_b, label) {
  comparison <- compare_run_directories(run_a, run_b)
  if (!all(comparison$identical)) {
    print(comparison[identical == FALSE])
    stop(label, ": repeat runs differ", call. = FALSE)
  }
  stopifnot(nrow(comparison) >= 5L)
}

cat("Test 1: two in-memory audits are identical\n")
memory_case <- make_case("memory", "in_memory")
run_1 <- audit_once(memory_case)
Sys.sleep(1.1)
run_2 <- audit_once(memory_case)
stopifnot(!identical(run_1, run_2))
expect_identical_runs(run_1, run_2, "in_memory audit")

cat("Test 2: two partitioned audits of three files are identical\n")
partition_case <- make_case("partitioned", "partitioned_hash", files = 3L)
part_1 <- audit_once(partition_case)
Sys.sleep(1.1)
part_2 <- audit_once(partition_case)
expect_identical_runs(part_1, part_2, "partitioned audit")

cat("Test 3: two approved pipelines give identical decisions and cleaned layers\n")
pipeline_case <- make_case("pipeline", "in_memory")
for (i in 1:2) {
  result <- run_script("audit_decide_clean.R",
                       c(pipeline_case$profile_path, "--approved-by", "deterministic-test-suite"))
  if (!identical(as.integer(result$status), 0L)) {
    cat(result$output, sep = "\n")
    stop("Pipeline failed", call. = FALSE)
  }
  Sys.sleep(1.1)
}
results_directory <- file.path(pipeline_case$directory, "results")
audit_runs <- sort(list.files(results_directory, pattern = "^cgm-quality-audit-", full.names = TRUE))
cleaning_runs <- sort(list.files(results_directory, pattern = "^cgm-cleaning-", full.names = TRUE))
stopifnot(length(audit_runs) == 2L, length(cleaning_runs) == 2L)
pipeline_runs <- list(
  list(audit = audit_runs[[1]], cleaning = cleaning_runs[[1]]),
  list(audit = audit_runs[[2]], cleaning = cleaning_runs[[2]])
)
expect_identical_runs(pipeline_runs[[1]]$audit, pipeline_runs[[2]]$audit, "pipeline audit + decision")
expect_identical_runs(pipeline_runs[[1]]$cleaning, pipeline_runs[[2]]$cleaning, "cleaning")

cat("Test 4: a changed reading is reported as a difference\n")
changed <- copy(observations)
changed[5, glucose_value := "450"]
changed_case <- make_case("changed", "in_memory", data = changed)
changed_run <- audit_once(changed_case)
comparison <- compare_run_directories(run_1, changed_run)
stopifnot(!all(comparison$identical),
          "quality_summary.csv" %in% comparison[identical == FALSE, file])
script_result <- run_script("check_idempotence.R", c(run_1, changed_run))
stopifnot(identical(as.integer(script_result$status), 1L))
script_result <- run_script("check_idempotence.R", c(run_1, run_2))
stopifnot(identical(as.integer(script_result$status), 0L))

cat("All idempotence tests passed.\n")
