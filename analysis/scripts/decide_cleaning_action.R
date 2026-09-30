#!/usr/bin/env Rscript

# Classify a completed audit run against the governed cleaning decision policy.
#
# Usage:
#   Rscript analysis/scripts/decide_cleaning_action.R AUDIT_RUN_DIR [POLICY.yaml]
#
# Writes cleaning_decision.yaml and cleaning_decision.md into AUDIT_RUN_DIR and
# exits 0 for auto_clean_approved / no_cleaning_required, 3 for
# human_review_required, and 4 for blocked, so callers can branch without
# parsing output.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_cleaning_decision.R"))

arguments <- commandArgs(trailingOnly = TRUE)
if (!length(arguments)) {
  stop(
    "Usage: Rscript decide_cleaning_action.R AUDIT_RUN_DIR [POLICY.yaml]",
    call. = FALSE
  )
}
run_directory <- normalizePath(arguments[[1]], mustWork = TRUE)
policy_path <- if (length(arguments) >= 2L) {
  normalizePath(arguments[[2]], mustWork = TRUE)
} else {
  file.path(analysis_root, "config", "cleaning_decision_policy.yaml")
}

policy <- read_decision_policy(policy_path)
checklist <- yaml::read_yaml(file.path(analysis_root, "config", "cgm_quality_checklist.yaml"))
audit <- load_audit_run(run_directory, policy)
decision_bundle <- evaluate_cleaning_decision(audit, policy, checklist)
paths <- write_cleaning_decision(decision_bundle, run_directory)

verdict <- decision_bundle$decision$verdict
message("Cleaning decision verdict: ", verdict)
message("Decision file: ", paths$yaml)
message("Review packet: ", paths$markdown)

exit_status <- switch(
  verdict,
  auto_clean_approved = 0L,
  no_cleaning_required = 0L,
  human_review_required = 3L,
  blocked = 4L,
  stop("Unknown verdict: ", verdict, call. = FALSE)
)
quit(save = "no", status = exit_status)
