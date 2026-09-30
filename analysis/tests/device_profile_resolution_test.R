#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_device_profiles.R"))

config_path <- file.path(analysis_root, "config", "analysis_config.yaml")
config <- read_analysis_config(config_path)
checklist <- read_quality_checklist(config)
registry <- read_device_profile_registry(config)
stopifnot(isTRUE(validate_device_profile_registry(registry, checklist)))

known <- resolve_device_profile(
  list(device = list(profile_id = "dexcom_g6_api_v3_us")),
  registry
)

g7_api <- resolve_device_profile(
  list(device = list(profile_id = "dexcom_g7_10day_api_v3_us")),
  registry
)
stopifnot(
  identical(g7_api$id, "dexcom_g7_10day_api_v3_us"),
  identical(g7_api$verification_status, "authoritative_documented"),
  identical(g7_api$identity$model, "G7 10-day"),
  identical(g7_api$identity$source_system, "Dexcom API v3"),
  g7_api$parameters$acquisition$nominal_interval_minutes == 5,
  g7_api$parameters$acquisition$maximum_wear_hours == 252,
  g7_api$parameters$glucose$primary_censor_mapping_mg_dl$low == 39,
  g7_api$parameters$glucose$primary_censor_mapping_mg_dl$high == 401,
  device_rule_enabled(g7_api, "VALUE-003"),
  device_rule_enabled(g7_api, "VALUE-004"),
  device_rule_enabled(g7_api, "COMPLETE-001"),
  device_rule_enabled(g7_api, "ANALYSIS-003")
)
stopifnot(
  identical(known$id, "dexcom_g6_api_v3_us"),
  identical(known$verification_status, "authoritative_documented"),
  device_rule_enabled(known, "VALUE-003"),
  device_rule_enabled(known, "VALUE-004"),
  device_rule_enabled(known, "COMPLETE-001"),
  device_rule_enabled(known, "ANALYSIS-003")
)

unverified <- resolve_device_profile(
  list(device = list(profile_id = "unverified")),
  registry
)
stopifnot(
  identical(unverified$verification_status, "unverified"),
  !device_rule_enabled(unverified, "VALUE-003"),
  !device_rule_enabled(unverified, "VALUE-004"),
  !device_rule_enabled(unverified, "COMPLETE-001"),
  !device_rule_enabled(unverified, "ANALYSIS-003")
)

unknown_error <- tryCatch({
  resolve_device_profile(
    list(device = list(profile_id = "invented_device")),
    registry
  )
  NULL
}, error = identity)
stopifnot(
  inherits(unknown_error, "error"),
  grepl("Unknown device profile", conditionMessage(unknown_error), fixed = TRUE)
)

unsafe_registry <- registry
unsafe_registry$profiles$unverified$enabled_rule_ids <- "VALUE-004"
unsafe_error <- tryCatch({
  validate_device_profile_registry(unsafe_registry, checklist)
  NULL
}, error = identity)
stopifnot(inherits(unsafe_error, "error"))

temporary_root <- tempfile("cgm-device-profile-test-")
dir.create(temporary_root, recursive = TRUE)
input_path <- file.path(temporary_root, "input.parquet")
fixture <- data.frame(
  participant = c("P1", "P1", "P1", "P2"),
  reading_time = as.POSIXct(
    c(
      "2026-01-01 00:00:00",
      "2026-01-01 00:05:00",
      "2026-01-01 00:30:00",
      "2026-01-01 00:00:00"
    ),
    tz = "UTC"
  ),
  glucose_result = c("100", "Low", "500", "High"),
  censor_state = c("none", "low", "none", "high"),
  stringsAsFactors = FALSE
)
write_parquet(fixture, input_path, compression = "zstd")
input_md5 <- unname(tools::md5sum(input_path))

base_profile <- list(
  project = "unverified_device_safety_test",
  input = list(path = input_path, format = "parquet"),
  columns = list(
    patient_id = "participant",
    timestamp = "reading_time",
    glucose = "glucose_result",
    glucose_censor = "censor_state"
  ),
  time = list(
    timezone = "UTC",
    timestamp_semantics = "offset_aware_instant"
  ),
  device = list(profile_id = "unverified"),
  glucose_unit = "mg/dL",
  profile = "structural_screen_v1",
  mode = "audit_only"
)

assert_unverified_run <- function(script_name, output_name, execution) {
  profile <- base_profile
  profile$output_directory <- file.path(temporary_root, output_name)
  profile$execution <- execution
  profile_path <- file.path(temporary_root, paste0(output_name, ".yaml"))
  write_yaml(profile, profile_path)
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(file.path(analysis_root, "scripts", script_name), profile_path)
  )
  stopifnot(identical(status, 0L))
  run_directory <- read_yaml(file.path(
    profile$output_directory,
    "latest_run.yaml"
  ))$output_directory
  summary <- fread(file.path(run_directory, "quality_summary.csv"))
  for (rule_id in c("VALUE-003", "VALUE-004", "COMPLETE-001", "ANALYSIS-003")) {
    target_rule_id <- rule_id
    row <- summary[summary$rule_id == target_rule_id]
    stopifnot(
      nrow(row) == 1L,
      identical(row$result_status, "skipped"),
      identical(row$execution_coverage, "not_executed")
    )
  }
  issues <- as.data.table(read_parquet(file.path(
    run_directory,
    "quality_issues.parquet"
  )))
  stopifnot(!any(c(
    "VALUE-003", "VALUE-004", "COMPLETE-001", "ANALYSIS-003"
  ) %in% issues$rule_id))
  intervals <- as.data.table(read_parquet(file.path(
    run_directory,
    "participant_interval_profile.parquet"
  )))
  stopifnot(
    all(is.na(intervals$pct_intervals_expected_range)),
    all(is.na(intervals$pct_intervals_within_regularity)),
    all(is.na(intervals$gaps_over_device_threshold))
  )
  manifest <- read_yaml(file.path(run_directory, "run_manifest.yaml"))
  stopifnot(
    identical(manifest$device$profile_id, "unverified"),
    identical(manifest$device$verification_status, "unverified"),
    nzchar(manifest$checksums$device_profiles_md5),
    identical(unname(tools::md5sum(input_path)), input_md5)
  )
  invisible(run_directory)
}

assert_unverified_run(
  "run_cgm_quality_audit.R",
  "in-memory-results",
  list(engine = "in_memory", max_rows_in_memory = 1000)
)
assert_unverified_run(
  "run_cgm_quality_audit_partitioned.R",
  "partitioned-results",
  list(
    engine = "partitioned_hash",
    batch_size = 2,
    hash_buckets = 16,
    max_rows_per_bucket = 1000,
    input_fingerprint = "md5",
    keep_staging = FALSE,
    protected_output_confirmed = TRUE
  )
)

cat("Device-profile resolution and safe non-evaluation test passed\n")
