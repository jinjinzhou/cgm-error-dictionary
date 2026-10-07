#!/usr/bin/env Rscript

# COMPLETE-002: coverage of a declared 14-day analysis window.
#
# Covers:
#   1. Both engines report participants below 70% of the expected readings
#      in the first 14 days from their first reading, and only them.
#   2. Duplicated readings do not raise coverage above the real share.
#   3. Readings after the window do not count.
#   4. Without a window the rule is skipped; an invalid window stops the audit.
#   5. Nothing is excluded: the rule is reported only.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_coverage_checks.R"))
rscript_binary <- file.path(R.home("bin"), "Rscript")
`%||%` <- function(x, y) if (is.null(x)) y else x
test_root <- Sys.getenv("COMPLETE002_TEST_ROOT", file.path(tempdir(), paste0("complete002-test-", Sys.getpid())))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

t0 <- as.POSIXct("2026-02-01", tz = "UTC")
slots <- 0:(14 * 288 - 1)                       # 4,032 expected readings
reading <- function(id, index) data.table(
  person_key = id,
  reading_time = format(t0 + 300 * index, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  glucose_value = as.character(120 + index %% 30)
)
full <- reading("FULL", slots)                                   # 100%
half <- reading("HALF", slots[slots %% 2 == 0])                  # 50%
short <- reading("SHORT", slots[slots < 9 * 288])                # 9 of 14 days, 64.3%
duplicated_half <- rbind(half, half)[, person_key := "DUPHALF"]  # still 50%
late <- reading("LATE", c(slots[slots < 10 * 288], 14 * 288 + 0:2000))  # 71.4%, extra data after the window
observations <- rbind(full, half, short, duplicated_half, late)
expected_low <- c("DUPHALF", "HALF", "SHORT")

cat("Test 0: coverage calculation\n")
temporal <- data.table(
  patient_id = observations$person_key,
  timestamp = as.POSIXct(observations$reading_time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
)
coverage <- compute_window_coverage(temporal, 14, 5)
setkey(coverage, patient_id)
stopifnot(
  coverage["FULL", coverage_pct] == 100,
  coverage["HALF", coverage_pct] == 50,
  coverage["DUPHALF", coverage_pct] == 50,
  abs(coverage["SHORT", coverage_pct] - 100 * 9 / 14) < 1e-9,
  abs(coverage["LATE", coverage_pct] - 100 * 10 / 14) < 1e-9,
  coverage["LATE", records_in_window] == 10 * 288
)

run_case <- function(name, engine, window = list(days = 14, anchor = "first_reading")) {
  directory <- file.path(test_root, name)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  write_parquet(observations, file.path(directory, "observations.parquet"))
  execution <- if (identical(engine, "in_memory")) {
    list(engine = engine, max_rows_in_memory = 1000000, protected_output_confirmed = TRUE)
  } else {
    list(engine = engine, batch_size = 2000, hash_buckets = 16,
         max_rows_per_bucket = 100000, input_fingerprint = "md5",
         keep_staging = FALSE, protected_output_confirmed = TRUE)
  }
  profile <- list(
    project = name,
    input = list(path = "observations.parquet", format = "parquet"),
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
  if (!is.null(window)) profile$analysis_window <- window
  profile_path <- file.path(directory, "dataset_profile.yaml")
  write_yaml(profile, profile_path)
  output <- suppressWarnings(system2(
    rscript_binary,
    shQuote(c(file.path(analysis_root, "scripts", "audit_cgm.R"), profile_path)),
    stdout = TRUE, stderr = TRUE
  ))
  status <- as.integer(attr(output, "status") %||% 0L)
  if (status != 0L) return(list(status = status, output = output))
  run <- read_yaml(file.path(directory, "results", "latest_run.yaml"))$output_directory
  list(
    status = status,
    summary = fread(file.path(run, "quality_summary.csv")),
    issues = as.data.table(read_parquet(file.path(run, "quality_issues.parquet")))
  )
}

cat("Test 1-3: both engines report the same low-coverage participants\n")
for (engine in c("in_memory", "partitioned_hash")) {
  result <- run_case(paste0("window_", engine), engine)
  if (result$status != 0L) {
    cat(result$output, sep = "\n")
    stop(engine, " audit failed", call. = FALSE)
  }
  row <- result$summary[rule_id == "COMPLETE-002"]
  issues <- result$issues[rule_id == "COMPLETE-002"]
  stopifnot(
    row$result_status == "warning",
    row$execution_coverage == "full",
    identical(sort(issues$patient_id), expected_low),
    all(grepl("^coverage_pct=", issues$original_value)),
    issues[patient_id == "HALF", original_value] == "coverage_pct=50.0; readings=2016 of 4032 expected"
  )
}

cat("Test 4: no window, or an invalid window\n")
no_window <- run_case("no_window", "in_memory", window = NULL)
stopifnot(no_window$summary[rule_id == "COMPLETE-002", result_status] == "skipped")
invalid <- run_case("invalid_window", "in_memory", window = list(days = -1))
stopifnot(invalid$status != 0L,
          any(grepl("analysis_window.days must be one positive number", invalid$output)))

cat("Test 5: COMPLETE-002 is report-only\n")
checklist <- read_yaml(file.path(analysis_root, "config", "cgm_quality_checklist.yaml"))
rule <- Filter(function(r) identical(r$id, "COMPLETE-002"), checklist$rules)[[1]]
stopifnot(rule$default_action == "sensitivity_analysis",
          isTRUE(rule$parameters$report_without_excluding))

cat("All COMPLETE-002 coverage tests passed.\n")
