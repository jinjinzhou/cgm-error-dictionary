#!/usr/bin/env Rscript

# FILE-003 row-level unit screen.
#
# Covers:
#   1. The tool-audit file F11 (last four days written in mmol/L under a mg/dL
#      header) fails FILE-003 in both engines with the same findings, and the
#      decision routes FILE-003 to human review; nothing is converted.
#   2. The clean reference file R0A passes FILE-003 with no finding.
#   3. A mmol/L-declared file whose last day is in mg/dL is flagged.
#   4. A short run below the threshold is not flagged as FILE-003 (VALUE-004
#      still reports the values), and censored Low/High readings do not break
#      or create runs.
#   5. An unknown unit still fails FILE-003 and the screen is reported as not
#      executed.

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
test_root <- file.path(tempdir(), paste0("unit-switch-test-", Sys.getpid()))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

read_fixture <- function(file_name) {
  x <- fread(
    file.path(analysis_root, "tool_audit", "fixtures", file_name),
    colClasses = "character"
  )[`Event Type` == "EGV"]
  data.table(
    person_key = "A",
    reading_time = x[["Timestamp (YYYY-MM-DDThh:mm:ss)"]],
    glucose_value = x[["Glucose Value (mg/dL)"]]
  )
}

run_case <- function(name, data, unit = "mg/dL", engine = "in_memory",
                     script = "audit_cgm.R") {
  directory <- file.path(test_root, name)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  data_path <- file.path(directory, "observations.parquet")
  write_parquet(data, data_path)
  execution <- if (identical(engine, "in_memory")) {
    list(engine = engine, max_rows_in_memory = 1000000,
         protected_output_confirmed = TRUE)
  } else {
    list(engine = engine, batch_size = 1000, hash_buckets = 16,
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
    glucose_unit = unit,
    profile = "conservative_cgm_v1",
    mode = "audit_only",
    output_directory = "results",
    execution = execution
  )
  profile_path <- file.path(directory, "dataset_profile.yaml")
  write_yaml(profile, profile_path)
  input_md5 <- unname(tools::md5sum(data_path))
  output <- suppressWarnings(system2(
    rscript_binary,
    shQuote(c(file.path(analysis_root, "scripts", script), profile_path)),
    stdout = TRUE, stderr = TRUE
  ))
  run <- yaml::read_yaml(file.path(directory, "results", "latest_run.yaml"))$output_directory
  stopifnot(identical(unname(tools::md5sum(data_path)), input_md5))
  list(
    status = attr(output, "status") %||% 0L,
    output = output,
    run = run,
    summary = fread(file.path(run, "quality_summary.csv")),
    issues = as.data.table(read_parquet(file.path(run, "quality_issues.parquet")))
  )
}
file003 <- function(result) result$summary[rule_id == "FILE-003"]
switch_issues <- function(result) {
  result$issues[rule_id == "FILE-003" & grepl("possible unit change", reason)]
}

cat("Test 1: F11 unit switch fails FILE-003 in both engines\n")
f11 <- read_fixture("F11_FILE-003_unit_switch.csv")
f11_values <- suppressWarnings(as.numeric(f11$glucose_value))
switch_start <- which(f11_values < 25)[[1]]
memory <- run_case("f11_memory", f11)
partitioned <- run_case("f11_partitioned", f11, engine = "partitioned_hash")
for (result in list(memory, partitioned)) {
  runs <- switch_issues(result)
  stopifnot(
    file003(result)$result_status == "failed",
    grepl("possible unit change within the file", file003(result)$status_reason),
    nrow(runs) >= 1L,
    sum(runs$affected_record_count) >= 0.95 * (nrow(f11) - switch_start + 1),
    min(runs$timestamp) == as.POSIXct(f11$reading_time[[switch_start]],
                                       format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  )
}
stopifnot(identical(
  switch_issues(memory)[order(timestamp), .(timestamp, original_value, affected_record_count)],
  switch_issues(partitioned)[order(timestamp), .(timestamp, original_value, affected_record_count)]
))

# The decision routes FILE-003 to human review; no conversion is planned.
decision_case <- run_case("f11_decision", f11, script = "audit_decide_clean.R")
stopifnot(identical(as.integer(decision_case$status), 3L))
decision <- yaml::read_yaml(file.path(decision_case$run, "cleaning_decision.yaml"))
human_ids <- vapply(decision$human_review_items, function(x) x$rule_id, character(1))
plan_ids <- vapply(decision$plan, function(x) x$rule_id, character(1))
stopifnot("FILE-003" %in% human_ids, !"FILE-003" %in% plan_ids)

cat("Test 2: the clean reference file passes FILE-003\n")
clean <- run_case("r0a", read_fixture("R0A_reference_person_A.csv"))
stopifnot(
  file003(clean)$result_status == "passed",
  !nrow(switch_issues(clean)),
  grepl("no run of 12 or more consecutive readings", file003(clean)$status_reason)
)

cat("Test 3: mg/dL readings inside a mmol/L-declared file are flagged\n")
slots <- format(as.POSIXct("2026-02-01", tz = "UTC") + 300 * 0:575,
                "%Y-%m-%dT%H:%M:%S", tz = "UTC")
mmol_values <- round(6 + 2 * sin(seq_along(slots) / 20), 1)
mixed <- data.table(person_key = "M", reading_time = slots,
                    glucose_value = as.character(mmol_values))
mixed[289:576, glucose_value := as.character(round(mmol_values[289:576] * 18))]
mmol_case <- run_case("mmol_declared", mixed, unit = "mmol/L")
stopifnot(
  file003(mmol_case)$result_status == "failed",
  sum(switch_issues(mmol_case)$affected_record_count) == 288
)

cat("Test 4: short runs are not flagged; censored readings are skipped\n")
short <- data.table(person_key = "S", reading_time = slots,
                    glucose_value = as.character(120 + seq_along(slots) %% 30))
short[100:110, glucose_value := "8.5"]          # 11 readings: below the threshold
short[300:320, glucose_value := "Low"]          # censored, not a unit signal
short_case <- run_case("short_run", short)
stopifnot(
  file003(short_case)$result_status == "passed",
  !nrow(switch_issues(short_case)),
  short_case$summary[rule_id == "VALUE-004", affected_records] == 11
)

cat("Test 5: an unknown unit still fails and the screen is not executed\n")
unknown <- run_case("unknown_unit", short, unit = "unknown")
stopifnot(
  file003(unknown)$result_status == "failed",
  !nrow(switch_issues(unknown))
)

cat("All unit-switch tests passed.\n")
