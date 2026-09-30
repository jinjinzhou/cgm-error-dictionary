#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
example_dir <- dirname(script_path)
configured_root <- Sys.getenv("CGM_FRAMEWORK_ROOT", unset = "")
project_root <- if (nzchar(configured_root)) {
  normalizePath(configured_root, mustWork = TRUE)
} else {
  normalizePath(file.path(example_dir, "..", ".."), mustWork = TRUE)
}
profile_path <- file.path(example_dir, "dataset_profile.generated.yaml")
launcher <- file.path(project_root, "analysis", "scripts", "audit_cgm.R")

status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(launcher, profile_path)
)
if (!identical(status, 0L)) stop("Synthetic audit failed.", call. = FALSE)

pointer <- read_yaml(file.path(example_dir, "results", "latest_run.yaml"))
run_dir <- normalizePath(pointer$output_directory, mustWork = TRUE)
summary <- fread(file.path(run_dir, "quality_summary.csv"))
issues <- read_parquet(file.path(run_dir, "quality_issues.parquet"))
expected <- read_yaml(file.path(example_dir, "expected_findings.yaml"))

expected_rules <- names(expected$rules)
observed_rules <- unique(issues$rule_id)
missing_rules <- setdiff(expected_rules, observed_rules)
if (length(missing_rules)) {
  stop(
    "Expected synthetic findings were absent: ",
    paste(missing_rules, collapse = ", "),
    call. = FALSE
  )
}

dataset_summary <- fread(file.path(run_dir, "dataset_summary.csv"))
stopifnot(
  dataset_summary$rows[[1]] == expected$source_rows,
  dataset_summary$valid_participants[[1]] == expected$valid_participants
)
for (rule_id in expected_rules) {
  target_rule_id <- rule_id
  observed <- summary[rule_id == target_rule_id]
  target <- expected$rules[[rule_id]]
  stopifnot(
    nrow(observed) == 1L,
    identical(observed$result_status[[1]], target$result_status),
    observed$finding_count[[1]] == target$finding_count,
    observed$affected_records[[1]] == target$affected_records
  )
}

verification <- list(
  status = "passed",
  verified_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  run_directory = run_dir,
  source_rows = expected$source_rows,
  expected_rules = as.list(expected_rules),
  observed_rules = as.list(sort(observed_rules)),
  raw_input_modified = FALSE
)
write_yaml(verification, file.path(example_dir, "results", "verification.yaml"))
cat("Synthetic verification passed.\n")
cat("Review:", file.path(run_dir, "quality_report.md"), "\n")
