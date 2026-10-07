#!/usr/bin/env Rscript

# VALUE-003 numeric censor codes: a device profile that declares
# numeric_censor_codes_mg_dl (Dexcom exports write Low/High as 39/401 mg/dL)
# classifies those numbers as censored exactly like the Low/High tokens.
#
# Covers:
#   1. Both engines count numeric 39/401 together with Low/High tokens, and
#      the original values are preserved.
#   2. The cleaning engine standardizes them as censored (logged, never
#      excluded) and the cleaned layer carries the censor state.
#   3. A profile without numeric codes, and a mmol/L dataset, leave numbers
#      unclassified.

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
test_root <- file.path(tempdir(), paste0("value003-numeric-test-", Sys.getpid()))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

slots <- format(as.POSIXct("2026-04-01", tz = "UTC") + 300 * 0:287,
                "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
values <- as.character(120 + 0:287 %% 40)
values[c(10, 11, 12)] <- "39"
values[c(100, 101)] <- "401"
values[[150]] <- "Low"
values[[200]] <- "High"
observations <- data.table(person_key = "N", reading_time = slots, glucose_value = values)
expected_censored <- 7

run_case <- function(name, data, device = "dexcom_g6_api_v3_us", unit = "mg/dL",
                     engine = "in_memory", approve = FALSE) {
  directory <- file.path(test_root, name)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  data_path <- file.path(directory, "observations.parquet")
  write_parquet(data, data_path)
  execution <- if (identical(engine, "in_memory")) {
    list(engine = engine, max_rows_in_memory = 1000000, protected_output_confirmed = TRUE)
  } else {
    list(engine = engine, batch_size = 100, hash_buckets = 16,
         max_rows_per_bucket = 100000, input_fingerprint = "md5",
         keep_staging = FALSE, protected_output_confirmed = TRUE)
  }
  profile <- list(
    project = name,
    input = list(path = "observations.parquet", format = "parquet"),
    columns = list(patient_id = "person_key", timestamp = "reading_time",
                   glucose = "glucose_value"),
    time = list(timezone = "UTC", timestamp_semantics = "offset_aware_instant"),
    device = list(profile_id = device),
    glucose_unit = unit,
    profile = "conservative_cgm_v1",
    mode = "audit_only",
    output_directory = "results",
    execution = execution
  )
  profile_path <- file.path(directory, "dataset_profile.yaml")
  write_yaml(profile, profile_path)
  script <- if (approve) "audit_decide_clean.R" else "audit_cgm.R"
  arguments <- c(file.path(analysis_root, "scripts", script), profile_path)
  if (approve) arguments <- c(arguments, "--approved-by", "deterministic-test-suite")
  output <- suppressWarnings(system2(rscript_binary, shQuote(arguments),
                                     stdout = TRUE, stderr = TRUE))
  status <- attr(output, "status") %||% 0L
  if (!identical(as.integer(status), 0L)) {
    cat(output, sep = "\n")
    stop(name, ": exit status ", status, call. = FALSE)
  }
  run <- read_yaml(file.path(directory, "results", "latest_run.yaml"))$output_directory
  list(
    directory = directory,
    summary = fread(file.path(run, "quality_summary.csv")),
    issues = as.data.table(read_parquet(file.path(run, "quality_issues.parquet")))
  )
}
censored_records <- function(result) {
  result$summary[rule_id == "VALUE-003", affected_records]
}

cat("Test 1: numeric 39/401 are censored like Low/High in both engines\n")
for (engine in c("in_memory", "partitioned_hash")) {
  result <- run_case(paste0("dexcom_", engine), observations, engine = engine)
  issue <- result$issues[rule_id == "VALUE-003"]
  stopifnot(
    censored_records(result) == expected_censored,
    identical(issue$original_value, "Low=4; High=3"),
    result$summary[rule_id == "VALUE-004", result_status] == "passed"
  )
}

cat("Test 2: cleaning standardizes them and keeps every reading\n")
cleaned_case <- run_case("dexcom_clean", observations, approve = TRUE)
cleaning_run <- list.files(file.path(cleaned_case$directory, "results"),
                           pattern = "^cgm-cleaning-", full.names = TRUE)
stopifnot(length(cleaning_run) == 1L)
log <- as.data.table(read_parquet(file.path(cleaning_run, "cleaning_log.parquet")))
cleaned <- as.data.table(read_parquet(file.path(cleaning_run, "observations_cleaned.parquet")))
stopifnot(
  nrow(cleaned) == nrow(observations),
  !nrow(log[disposition == "excluded"]),
  nrow(log[rule_id == "VALUE-003" & disposition == "standardized"]) == expected_censored,
  sum(cleaned$glucose_censor == "low") == 4,
  sum(cleaned$glucose_censor == "high") == 3,
  all(cleaned[glucose_censor == "low", glucose_mg_dl] == 39),
  all(cleaned[glucose_censor == "high", glucose_mg_dl] == 401)
)

cat("Test 3: no numeric codes without a declaration, or in mmol/L\n")
other <- run_case("medtronic", observations, device = "medtronic_ipro2_public_colas_2019")
stopifnot(censored_records(other) == 2)
mmol <- copy(observations)
mmol[, glucose_value := suppressWarnings(ifelse(glucose_value %in% c("Low", "High"), glucose_value,
                               as.character(round(as.numeric(glucose_value) / 18, 1))))]
mmol[c(10, 100), glucose_value := c("39", "401")]   # implausible in mmol/L
mmol_case <- run_case("mmol", mmol, unit = "mmol/L")
stopifnot(censored_records(mmol_case) == 2)

cat("All VALUE-003 numeric code tests passed.\n")
