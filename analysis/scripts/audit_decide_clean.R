#!/usr/bin/env Rscript

# One-command governed pipeline: audit -> decision -> (cleaning -> verification
# re-audit). Fail-closed at every step.
#
# Usage:
#   Rscript analysis/scripts/audit_decide_clean.R DATASET_PROFILE.yaml \
#     [--policy POLICY.yaml] [--approved-by NAME] [--approval-note TEXT]
#
# Exit codes:
#   0 pipeline complete (cleaned + verified, or no cleaning required)
#   3 stopped for human review (packet written; re-run with --approved-by)
#   4 blocked (stop-class findings or audit failure)
#   5 verification failed (cleaning did not resolve a planned rule)

suppressPackageStartupMessages(library(yaml))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
rscript_binary <- file.path(R.home("bin"), "Rscript")
`%||%` <- function(x, y) if (is.null(x)) y else x

arguments <- commandArgs(trailingOnly = TRUE)
positional <- character()
passthrough <- character()
policy_path <- file.path(analysis_root, "config", "cleaning_decision_policy.yaml")
argument_index <- 1L
while (argument_index <= length(arguments)) {
  argument <- arguments[[argument_index]]
  if (argument %in% c("--approved-by", "--approval-note")) {
    passthrough <- c(passthrough, argument, arguments[[argument_index + 1L]])
    argument_index <- argument_index + 2L
  } else if (argument == "--policy") {
    policy_path <- normalizePath(arguments[[argument_index + 1L]], mustWork = TRUE)
    argument_index <- argument_index + 2L
  } else {
    positional <- c(positional, argument)
    argument_index <- argument_index + 1L
  }
}
# A name made only of spaces names no designated reviewer; refuse it before any
# step runs.
if ("--approved-by" %in% passthrough) {
  name_index <- match("--approved-by", passthrough) + 1L
  passthrough[[name_index]] <- trimws(passthrough[[name_index]])
  if (!nzchar(passthrough[[name_index]])) {
    stop("--approved-by needs a person's name; it was empty.", call. = FALSE)
  }
}
if (!length(positional)) {
  stop(
    "Usage: Rscript audit_decide_clean.R DATASET_PROFILE.yaml ",
    "[--policy POLICY.yaml] [--approved-by NAME] [--approval-note TEXT]",
    call. = FALSE
  )
}
dataset_profile_path <- normalizePath(positional[[1]], mustWork = TRUE)
dataset_profile <- yaml::read_yaml(dataset_profile_path)

resolve_output_directory <- function(profile, profile_path) {
  output_directory <- profile$output_directory
  if (grepl("^([A-Za-z]:)?[/\\\\]", output_directory)) {
    normalizePath(output_directory, mustWork = FALSE)
  } else {
    normalizePath(file.path(dirname(profile_path), output_directory), mustWork = FALSE)
  }
}
base_output_directory <- resolve_output_directory(dataset_profile, dataset_profile_path)

run_step <- function(step_name, script, step_arguments) {
  message("\n=== ", step_name, " ===")
  # shQuote every element: system2 does not quote, and an approver name with
  # a space would otherwise be silently split and truncated.
  status <- system2(
    rscript_binary,
    shQuote(c(file.path(analysis_root, "scripts", script), step_arguments))
  )
  as.integer(status)
}

summary_out <- list(
  pipeline = "audit_decide_clean",
  started_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  dataset_profile = dataset_profile_path,
  policy = policy_path
)
# Who approved, and whether the command was typed in a terminal. Coding
# agents run commands without a terminal, so an approval they ran shows
# approval_from_terminal: false (as do scripted runs such as the paper demo
# and the tests). This is a record, not a block (docs/AGENT_WORKFLOW.md).
if ("--approved-by" %in% passthrough) {
  summary_out$approval <- list(
    approved_by = passthrough[[match("--approved-by", passthrough) + 1L]],
    approval_from_terminal = isTRUE(isatty(stdin()))
  )
}
finish <- function(status_code, extra = list()) {
  summary_out <- c(summary_out, extra)
  summary_out$finished_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  summary_out$exit_status <- status_code
  pointer_directory <- summary_out$audit_run_directory %||% base_output_directory
  dir.create(pointer_directory, recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(summary_out, file.path(pointer_directory, "pipeline_summary.yaml"))
  message("\nPipeline summary: ", file.path(pointer_directory, "pipeline_summary.yaml"))
  quit(save = "no", status = status_code)
}

# Step 1: audit (audit-only; refuses to modify anything by construction).
audit_status <- run_step("Step 1/4: audit", "audit_cgm.R", dataset_profile_path)
if (!identical(audit_status, 0L)) {
  finish(4L, list(
    outcome = "blocked",
    reason = "The audit did not complete; see its output above."
  ))
}
latest_pointer_path <- file.path(base_output_directory, "latest_run.yaml")
if (!file.exists(latest_pointer_path)) {
  finish(4L, list(outcome = "blocked", reason = "The audit wrote no latest_run.yaml pointer."))
}
audit_run_directory <- yaml::read_yaml(latest_pointer_path)$output_directory
summary_out$audit_run_directory <- audit_run_directory

# Step 2: deterministic decision.
decision_status <- run_step(
  "Step 2/4: cleaning decision",
  "decide_cleaning_action.R",
  c(audit_run_directory, policy_path)
)
decision <- yaml::read_yaml(file.path(audit_run_directory, "cleaning_decision.yaml"))
summary_out$decision_verdict <- decision$verdict
summary_out$decision_file <- file.path(audit_run_directory, "cleaning_decision.yaml")

if (identical(decision$verdict, "blocked")) {
  finish(4L, list(
    outcome = "blocked",
    reason = "Stop-class findings or incompatible versions; see cleaning_decision.md.",
    review_packet = file.path(audit_run_directory, "cleaning_decision.md")
  ))
}
if (identical(decision$verdict, "no_cleaning_required")) {
  finish(0L, list(
    outcome = "no_cleaning_required",
    review_packet = file.path(audit_run_directory, "cleaning_decision.md")
  ))
}
has_approval <- "--approved-by" %in% passthrough
if (identical(decision$verdict, "human_review_required") && !has_approval) {
  message(
    "\nHuman review is required before cleaning. Read the review packet, then ",
    "re-run this command with --approved-by \"Your Name\" to authorize the ",
    "recorded deterministic plan."
  )
  finish(3L, list(
    outcome = "human_review_required",
    review_packet = file.path(audit_run_directory, "cleaning_decision.md")
  ))
}

# Step 3: deterministic cleaning under the decision.
cleaning_status <- run_step(
  "Step 3/4: cleaning",
  "run_cgm_cleaning.R",
  c(dataset_profile_path, audit_run_directory, "--policy", policy_path, passthrough)
)
if (identical(cleaning_status, 6L)) {
  finish(3L, list(
    outcome = "approved_but_no_applicable_actions",
    reason = paste0(
      "The approval had nothing to apply: every modifying finding failed a ",
      "hard policy condition (for example a per-rule burden limit), so no ",
      "plan item exists. This needs a reviewed policy revision or upstream ",
      "data investigation, not a per-run approval."
    ),
    review_packet = file.path(audit_run_directory, "cleaning_decision.md")
  ))
}
if (!identical(cleaning_status, 0L)) {
  finish(4L, list(
    outcome = "cleaning_stopped",
    reason = "The cleaning engine refused or stopped; see its output above."
  ))
}
cleaning_pointer <- yaml::read_yaml(file.path(base_output_directory, "latest_cleaning_run.yaml"))
cleaning_run_directory <- cleaning_pointer$output_directory
summary_out$cleaning_run_directory <- cleaning_run_directory

# Step 4: verification re-audit of the cleaned layer.
cleaned_path <- file.path(cleaning_run_directory, "observations_cleaned.parquet")
# The cleaned layer holds system_time only when the input had a system clock
# with values; map it exactly when it is there.
cleaned_has_system_time <- "system_time" %in% names(arrow::open_dataset(cleaned_path)$schema)
verification_profile <- list(
  project = paste0(dataset_profile$project, "_cleaned_verification"),
  input = list(
    path = file.path(cleaning_run_directory, "observations_cleaned.parquet"),
    format = "parquet"
  ),
  columns = c(
    list(
      patient_id = "patient_id",
      timestamp = "timestamp",
      glucose = "glucose_mg_dl",
      glucose_original = "glucose_original",
      glucose_censor = "glucose_censor"
    ),
    if (cleaned_has_system_time) list(system_time = "system_time")
  ),
  time = c(
    list(
      timezone = "UTC",
      timestamp_semantics = dataset_profile$time$timestamp_semantics
    ),
    if (!is.null(dataset_profile$time$system_time_anchors_bins)) {
      list(system_time_anchors_bins = dataset_profile$time$system_time_anchors_bins)
    }
  ),
  device = dataset_profile$device,
  glucose_unit = "mg/dL",
  profile = dataset_profile$profile,
  mode = "audit_only",
  output_directory = file.path(cleaning_run_directory, "verification"),
  execution = dataset_profile$execution
)
verification_profile_path <- file.path(cleaning_run_directory, "verification_profile.yaml")
yaml::write_yaml(verification_profile, verification_profile_path)
verification_status <- run_step(
  "Step 4/4: verification re-audit",
  "audit_cgm.R",
  verification_profile_path
)
if (!identical(verification_status, 0L)) {
  finish(5L, list(
    outcome = "verification_failed",
    reason = "The verification re-audit did not complete."
  ))
}
verification_pointer <- yaml::read_yaml(
  file.path(cleaning_run_directory, "verification", "latest_run.yaml")
)
verification_run_directory <- verification_pointer$output_directory
summary_out$verification_run_directory <- verification_run_directory

verification_summary <- read.csv(
  file.path(verification_run_directory, "quality_summary.csv"),
  stringsAsFactors = FALSE
)
verification_dataset <- read.csv(
  file.path(verification_run_directory, "dataset_summary.csv"),
  stringsAsFactors = FALSE
)
exclusion_rules <- vapply(
  Filter(
    function(item) item$action %in% c("exclude_record", "exclude_conflict_group"),
    decision$plan
  ),
  function(item) item$rule_id,
  character(1)
)
unresolved <- verification_summary[
  verification_summary$rule_id %in% exclusion_rules &
    verification_summary$result_status == "failed",
]
if (nrow(unresolved)) {
  finish(5L, list(
    outcome = "verification_failed",
    reason = paste0(
      "Planned rules still fail on the cleaned layer: ",
      paste(unresolved$rule_id, collapse = ", ")
    )
  ))
}

message("\nAll planned rules are resolved on the cleaned layer.")
message("Cleaned data: ", file.path(cleaning_run_directory, "observations_cleaned.parquet"))
message("Verification status: ", verification_dataset$quality_status[[1]])
finish(0L, list(
  outcome = "cleaned_and_verified",
  verification_quality_status = verification_dataset$quality_status[[1]],
  planned_rules_resolved = as.list(exclusion_rules),
  cleaned_observations = file.path(cleaning_run_directory, "observations_cleaned.parquet"),
  cleaning_log = file.path(cleaning_run_directory, "cleaning_log.parquet"),
  note = paste0(
    "Warnings remaining on the cleaned layer are analysis-stage review items ",
    "(for example preserved censored states and interval regularity); they ",
    "are listed in the decision and cleaning manifests."
  )
))
