#!/usr/bin/env Rscript

# PROV-003: compare two output directories produced by re-running the same
# step (audit, decision, or cleaning) on identical inputs with the same code
# and configuration.
#
# Usage:
#   Rscript analysis/scripts/check_idempotence.R RUN_DIRECTORY_1 RUN_DIRECTORY_2
#
# Exit codes: 0 identical apart from run identifiers and times;
#             1 at least one file differs (listed on screen).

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

arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 2L) {
  stop("Usage: Rscript check_idempotence.R RUN_DIRECTORY_1 RUN_DIRECTORY_2", call. = FALSE)
}
checklist <- yaml::read_yaml(file.path(analysis_root, "config", "cgm_quality_checklist.yaml"))
rule_by_id <- stats::setNames(checklist$rules, vapply(checklist$rules, `[[`, character(1), "id"))
comparison <- compare_run_directories(
  arguments[[1]], arguments[[2]],
  tolerance = prov003_tolerance(rule_by_id)
)
print(comparison, nrows = 200)
if (all(comparison$identical)) {
  cat("PROV-003 passed: the two runs are identical apart from run identifiers and times.\n")
} else {
  cat("PROV-003 FAILED: ", sum(!comparison$identical), " file(s) differ.\n", sep = "")
  quit(save = "no", status = 1L)
}
