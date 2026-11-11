#!/usr/bin/env Rscript

# Deterministic cleaning runner. Applies ONLY the plan recorded in a governed
# cleaning decision to produce a new derived layer; raw inputs are never
# modified.
#
# Usage:
#   Rscript analysis/scripts/run_cgm_cleaning.R DATASET_PROFILE.yaml AUDIT_RUN_DIR \
#     [--policy POLICY.yaml] [--approved-by NAME] [--approval-note TEXT] \
#     [--config ANALYSIS_CONFIG.yaml]
#
# Verdict gate:
#   auto_clean_approved   -> runs without further input
#   human_review_required -> runs ONLY with --approved-by NAME (recorded)
#   no_cleaning_required  -> exits 0 without writing a cleaned layer
#   blocked               -> always refuses

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(dplyr)
  library(rlang)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_device_profiles.R"))
source(file.path(analysis_root, "R", "cgm_cleaning_decision.R"))
source(file.path(analysis_root, "R", "cgm_cleaning_apply.R"))

arguments <- commandArgs(trailingOnly = TRUE)
positional <- character()
approved_by <- ""
approval_note <- ""
policy_path <- file.path(analysis_root, "config", "cleaning_decision_policy.yaml")
config_path <- file.path(analysis_root, "config", "analysis_config.yaml")
argument_index <- 1L
while (argument_index <= length(arguments)) {
  argument <- arguments[[argument_index]]
  if (argument == "--approved-by") {
    approved_by <- arguments[[argument_index + 1L]]
    argument_index <- argument_index + 2L
  } else if (argument == "--approval-note") {
    approval_note <- arguments[[argument_index + 1L]]
    argument_index <- argument_index + 2L
  } else if (argument == "--policy") {
    policy_path <- arguments[[argument_index + 1L]]
    argument_index <- argument_index + 2L
  } else if (argument == "--config") {
    config_path <- arguments[[argument_index + 1L]]
    argument_index <- argument_index + 2L
  } else {
    positional <- c(positional, argument)
    argument_index <- argument_index + 1L
  }
}
# A name made only of spaces names no designated reviewer.
if ("--approved-by" %in% arguments && !nzchar(trimws(approved_by))) {
  stop("--approved-by needs a person's name; it was empty.", call. = FALSE)
}
approved_by <- trimws(approved_by)
if (length(positional) < 2L) {
  stop(
    "Usage: Rscript run_cgm_cleaning.R DATASET_PROFILE.yaml AUDIT_RUN_DIR ",
    "[--policy POLICY.yaml] [--approved-by NAME] [--approval-note TEXT]",
    call. = FALSE
  )
}
dataset_profile_path <- normalizePath(positional[[1]], mustWork = TRUE)
run_directory <- normalizePath(positional[[2]], mustWork = TRUE)

config <- read_analysis_config(normalizePath(config_path, mustWork = TRUE))
checklist <- read_quality_checklist(config)
device_registry <- read_device_profile_registry(config)
dataset_profile <- yaml::read_yaml(dataset_profile_path)
device_profile <- resolve_device_profile(dataset_profile, device_registry)
policy <- read_decision_policy(normalizePath(policy_path, mustWork = TRUE))

decision <- read_cleaning_decision(run_directory)
verdict <- decision$verdict

if (identical(verdict, "blocked")) {
  stop(
    "The cleaning decision verdict is `blocked`; cleaning is refused ",
    "regardless of approval. See cleaning_decision.md.",
    call. = FALSE
  )
}
if (identical(verdict, "no_cleaning_required")) {
  message("The decision found no approved modifying action; no cleaned layer is needed.")
  quit(save = "no", status = 0L)
}
if (identical(verdict, "human_review_required") && !nzchar(approved_by)) {
  stop(
    "The decision verdict is `human_review_required`. Review ",
    file.path(run_directory, "cleaning_decision.md"),
    " and re-run with --approved-by \"Your Name\" to authorize the recorded ",
    "plan. Approval authorizes ONLY the deterministic plan in the decision ",
    "file; findings outside the plan remain unresolved and are reported.",
    call. = FALSE
  )
}
if (!identical(verdict, "auto_clean_approved") &&
    !identical(verdict, "human_review_required")) {
  stop("Unknown decision verdict: ", verdict, call. = FALSE)
}
if (!identical(decision$policy$md5, policy$source_md5)) {
  stop(
    "The supplied policy file differs from the one the decision was made ",
    "with. Re-run the decision step or supply the original policy.",
    call. = FALSE
  )
}
if (!length(decision$plan)) {
  message(
    "The decision's deterministic plan is empty: every modifying finding ",
    "failed a hard policy condition (see cleaning_decision.md), so a ",
    "per-run approval has nothing it may apply. Resolving this requires a ",
    "reviewed policy revision or upstream data investigation."
  )
  quit(save = "no", status = 6L)
}

verify_decision_against_run(decision, run_directory)

resolve_user_path <- function(path, base_file, must_work = FALSE) {
  if (is_absolute_path(path)) {
    return(normalizePath(path, mustWork = must_work))
  }
  normalizePath(file.path(dirname(base_file), path), mustWork = must_work)
}
input_path <- resolve_user_path(
  dataset_profile$input$path, dataset_profile_path, must_work = TRUE
)
input_files <- if (dir.exists(input_path)) {
  sort(list.files(input_path, pattern = "[.]parquet$", full.names = TRUE, recursive = TRUE))
} else {
  input_path
}
if (!length(input_files) || any(!file.exists(input_files))) {
  stop("No readable Parquet input files were found.", call. = FALSE)
}
input_manifest <- verify_input_fingerprints(input_files, run_directory)
input_md5_before <- unname(tools::md5sum(input_files))

run_id <- paste0(
  "cgm-cleaning-", format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), "-", Sys.getpid()
)
base_output_directory <- resolve_user_path(
  dataset_profile$output_directory, dataset_profile_path, must_work = FALSE
)
output_directory <- file.path(base_output_directory, run_id)
if (normalizePath(output_directory, mustWork = FALSE) ==
    normalizePath(input_path, mustWork = FALSE)) {
  stop("The cleaning output directory cannot be the input path.", call. = FALSE)
}
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

message("Canonicalizing ", length(input_files), " input file(s)...")
canonical_bundle <- canonicalize_observations(input_files, dataset_profile, device_profile)
canonical <- canonical_bundle$canonical
recomputed <- recompute_plan_detections(canonical, device_profile)
verify_plan_counts(decision, recomputed)

applied <- apply_cleaning_plan(canonical, decision, checklist, run_id, recomputed)

rows_in <- nrow(canonical)
rows_retained <- nrow(applied$cleaned)
rows_excluded <- nrow(applied$excluded)
if (!identical(rows_in, rows_retained + rows_excluded)) {
  stop(
    "Reconciliation failed: ", rows_in, " input rows but ", rows_retained,
    " retained + ", rows_excluded, " excluded.",
    call. = FALSE
  )
}

participant_burden <- exact_participant_burden(canonical, applied$excluded)
burden_limit <- as.numeric(policy$burden_limits$max_participant_excluded_record_pct)
over_limit <- participant_burden[
  is.finite(excluded_pct) & excluded_pct > burden_limit
]
if (nrow(over_limit) && !nzchar(approved_by)) {
  fwrite(participant_burden, file.path(output_directory, "participant_burden_at_stop.csv"))
  yaml::write_yaml(
    list(
      run_id = run_id,
      status = "stopped_before_write",
      reason = paste0(
        nrow(over_limit), " participant(s) exceed the exact ",
        burden_limit, "% participant burden limit. The decision estimate did ",
        "not anticipate this; human review is required."
      ),
      participants_over_limit = nrow(over_limit),
      participant_file = "participant_burden_at_stop.csv"
    ),
    file.path(output_directory, "cleaning_manifest.yaml")
  )
  stop(
    "Exact participant burden exceeds the policy limit; cleaning stopped ",
    "before writing a cleaned layer. See ", output_directory,
    call. = FALSE
  )
}

write_parquet(
  applied$cleaned,
  file.path(output_directory, "observations_cleaned.parquet"),
  compression = "zstd"
)
write_parquet(
  applied$cleaning_log,
  file.path(output_directory, "cleaning_log.parquet"),
  compression = "zstd"
)
fwrite(participant_burden, file.path(output_directory, "participant_burden.csv"))

input_md5_after <- unname(tools::md5sum(input_files))
if (!identical(input_md5_before, input_md5_after)) {
  stop(
    "Input fingerprints changed during the cleaning run; investigate before ",
    "trusting any output.",
    call. = FALSE
  )
}

per_rule_detected <- lapply(decision$plan, function(item) {
  list(
    rule_id = item$rule_id,
    action = item$action,
    detected_affected_records = as.numeric(
      recomputed$audit_counts[[item$rule_id]] %||% item$planned_excluded_records
    )
  )
})
primary_attribution <- lapply(seq_len(nrow(applied$primary_attribution)), function(i) {
  list(
    rule_id = applied$primary_attribution$primary_rule_id[[i]],
    excluded_records = as.integer(applied$primary_attribution$N[[i]])
  )
})

manifest <- list(
  run_id = run_id,
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  status = "completed",
  engine = list(name = "run_cgm_cleaning", version = CLEANING_ENGINE_VERSION),
  raw_input_modified = FALSE,
  project = dataset_profile$project,
  decision = list(
    id = decision$id,
    verdict = decision$verdict,
    file = decision$source_path,
    md5 = decision$source_md5
  ),
  approval = list(
    mode = if (identical(verdict, "auto_clean_approved")) {
      "automatic_within_approved_policy"
    } else {
      "named_human_approval"
    },
    approved_by = approved_by,
    approval_note = approval_note,
    policy_id = decision$policy$id,
    policy_version = decision$policy$version,
    policy_md5 = decision$policy$md5
  ),
  audit_run = decision$audit_run["run_id"],
  input = list(
    path = input_path,
    parquet_files = length(input_files),
    rows = rows_in,
    fingerprint_verified_against_audit = attr(input_manifest, "fingerprint_method"),
    md5_verified_against_audit = identical(
      attr(input_manifest, "fingerprint_method"), "md5"
    )
  ),
  device = device_profile_manifest(device_profile),
  reconciliation = list(
    rows_in = rows_in,
    rows_retained = rows_retained,
    rows_excluded = rows_excluded,
    rows_standardized = as.integer(sum(applied$cleaned$cleaning_status == "standardized")),
    excluded_record_pct = round(100 * rows_excluded / rows_in, 4),
    per_rule_detected_records = per_rule_detected,
    per_rule_primary_attribution = primary_attribution,
    attribution_note = paste0(
      "One record can match several rules; primary attribution follows the ",
      "fixed precedence ", paste(CLEANING_RULE_PRECEDENCE, collapse = " > "),
      ". Detected counts therefore sum to at least the excluded total."
    )
  ),
  unresolved_findings = decision$human_review_items,
  analysis_stage_review_items = decision$analysis_stage_review_items,
  contract_notes = list(
    applied_rule_ids_encoding = "semicolon-delimited string, empty when unchanged"
  ),
  versions = list(
    checklist = decision$versions$checklist,
    audit_runner = decision$versions$audit_runner,
    decision_engine = decision$versions$decision_engine,
    cleaning_engine = CLEANING_ENGINE_VERSION
  ),
  outputs = list(
    observations_cleaned = "observations_cleaned.parquet",
    cleaning_log = "cleaning_log.parquet",
    participant_burden = "participant_burden.csv"
  )
)
yaml::write_yaml(manifest, file.path(output_directory, "cleaning_manifest.yaml"))

report_lines <- c(
  "# Cleaning run report",
  "",
  paste0("- Run: `", run_id, "`"),
  paste0("- Decision: `", decision$id, "` (verdict `", decision$verdict, "`)"),
  paste0("- Approval: ", if (nzchar(approved_by)) {
    paste0("approved by ", approved_by, ", the designated reviewer")
  } else {
    "automatic, inside the signed policy envelope"
  }),
  paste0("- Input rows: ", rows_in),
  paste0("- Retained: ", rows_retained, " (",
         sum(applied$cleaned$cleaning_status == "standardized"),
         " standardized, original representations preserved)"),
  paste0("- Excluded: ", rows_excluded, " (",
         round(100 * rows_excluded / rows_in, 2), "% of rows), each logged ",
         "with rule ID and reason in cleaning_log.parquet"),
  "",
  "## Primary exclusion attribution",
  "",
  if (nrow(applied$primary_attribution)) {
    paste0("- ", applied$primary_attribution$primary_rule_id, ": ",
           applied$primary_attribution$N, " record(s)")
  } else {
    "- none"
  },
  "",
  "## What this run did not do",
  "",
  paste0(
    "Raw inputs were not modified. Findings outside the deterministic plan ",
    "remain unresolved and are listed in cleaning_manifest.yaml under ",
    "unresolved_findings and analysis_stage_review_items. This cleaning does ",
    "not establish that any excluded record was physiologically false."
  ),
  ""
)
writeLines(paste(report_lines, collapse = "\n"), file.path(output_directory, "cleaning_report.md"))

yaml::write_yaml(
  list(run_id = run_id, output_directory = normalizePath(output_directory)),
  file.path(base_output_directory, "latest_cleaning_run.yaml")
)

message("Cleaning completed.")
message("Rows in: ", rows_in, "; retained: ", rows_retained, "; excluded: ", rows_excluded)
message("Output directory: ", normalizePath(output_directory))
