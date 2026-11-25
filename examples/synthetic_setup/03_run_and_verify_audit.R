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

# Every dictionary entry must give the result the answer key records: the
# injected errors are found, entries expected to find nothing find nothing,
# and entries expected not to run do not run.
expected_rules <- names(expected$rules)
observed_rules <- unique(issues$rule_id)
unkeyed <- setdiff(summary$rule_id, expected_rules)
unreported <- setdiff(expected_rules, summary$rule_id)
if (length(unkeyed) || length(unreported)) {
  stop(
    "The answer key and the audit list different entries. Not in the key: ",
    paste(unkeyed, collapse = ", "), "; not in the audit: ",
    paste(unreported, collapse = ", "), call. = FALSE
  )
}

dataset_summary <- fread(file.path(run_dir, "dataset_summary.csv"))
stopifnot(
  dataset_summary$rows[[1]] == expected$source_rows,
  dataset_summary$valid_participants[[1]] == expected$valid_participants
)
fields <- c("result_status", "execution_coverage", "finding_count", "affected_records")
mismatches <- unlist(lapply(expected_rules, function(rule_id) {
  target_rule_id <- rule_id
  observed <- summary[rule_id == target_rule_id]
  target <- expected$rules[[rule_id]]
  differ <- vapply(fields, function(field) {
    !identical(as.character(observed[[field]][[1]]), as.character(target[[field]]))
  }, logical(1))
  if (!any(differ)) return(NULL)
  paste0(rule_id, " (", target$kind, "): ", paste(sprintf(
    "%s expected %s, observed %s", fields[differ],
    vapply(fields[differ], function(f) as.character(target[[f]]), ""),
    vapply(fields[differ], function(f) as.character(observed[[f]][[1]]), "")
  ), collapse = "; "))
}))
if (length(mismatches)) {
  stop("The audit differs from the answer key:\n  ",
       paste(mismatches, collapse = "\n  "), call. = FALSE)
}
with_findings <- expected_rules[vapply(expected$rules, function(x) x$finding_count > 0, logical(1))]
missing_rules <- setdiff(with_findings, observed_rules)
if (length(missing_rules)) {
  stop(
    "Expected synthetic findings were absent from the issue log: ",
    paste(missing_rules, collapse = ", "),
    call. = FALSE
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
