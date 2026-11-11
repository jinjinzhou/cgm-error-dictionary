#!/usr/bin/env Rscript

# Steps 3, 6 and 7 of the agent-guided workflow (docs/AGENT_WORKFLOW.md):
# what the latest run of a project did, in a form a coding agent may read.
#
# Usage:
#   Rscript analysis/scripts/summarize_run_for_agent.R PROJECT_DIR
#
# Reads, in the project's results folder: the latest audit (quality_summary,
# dataset_summary), the cleaning decision, pipeline_summary.yaml, and the
# latest cleaning run (cleaning_manifest.yaml, the verification re-audit).
# Never reads or prints a per-participant or per-record file, and never
# prints the review packet's free text as written: only rule identifiers,
# the reasons the decision engine states, and counts. Counts from 1 to
# min_cell - 1 are shown as a band, and counts from which one could be
# worked out (an entry's findings next to its participants, say) as
# "withheld".
#
# At access level none, it prints only where the run stopped (exit status
# and outcome) and which files to open.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "agent_view.R"))
suppressPackageStartupMessages(library(data.table))

parsed <- parse_agent_arguments(commandArgs(trailingOnly = TRUE))
if (length(parsed$positional) != 1L) {
  stop("Usage: Rscript analysis/scripts/summarize_run_for_agent.R PROJECT_DIR", call. = FALSE)
}
project_dir <- normalizePath(path.expand(parsed$positional[[1]]), mustWork = TRUE)
access <- read_agent_access(project_dir)
stop_unless_ai_use_allowed(access, "summarize_run_for_agent")
k <- access$min_cell
runs <- locate_project_runs(project_dir)
lines <- agent_header(access, "Latest run")

if (is.null(runs$audit)) {
  emit(c(lines, "No audit has been run in this project yet (no results/latest_run.yaml)."))
  quit(save = "no")
}
exit_meaning <- c(
  "0" = "finished: nothing needed cleaning, or cleaning ran and was verified",
  "3" = "stopped for human review, or approved but nothing could be applied",
  "4" = "blocked, or the cleaning step refused",
  "5" = "cleaning ran but the re-audit did not confirm it"
)
pipeline_path <- file.path(runs$audit, "pipeline_summary.yaml")
pipeline <- if (file.exists(pipeline_path)) yaml::read_yaml(pipeline_path) else NULL
cleaning_matches <- !is.null(pipeline$cleaning_run_directory) &&
  !is.null(runs$cleaning) &&
  identical(normalizePath(pipeline$cleaning_run_directory, mustWork = FALSE),
            normalizePath(runs$cleaning, mustWork = FALSE))

# Where the run stopped: shown at every level.
lines <- c(lines, "", "## Where the run stopped")
if (is.null(pipeline)) {
  lines <- c(lines, "The latest audit was run without audit_decide_clean.R (no pipeline_summary.yaml).")
} else {
  code <- as.character(pipeline$exit_status %||% "NA")
  lines <- c(lines,
    paste0("Exit status: ", code, " (", exit_meaning[code] %||% "unknown", ")"),
    paste0("Outcome: ", pipeline$outcome %||% "NA"))
  if (!is.null(pipeline$approval)) {
    lines <- c(lines,
      paste0("Approved by: ", pipeline$approval$approved_by),
      paste0("Approval typed in a terminal: ",
             if (isTRUE(pipeline$approval$approval_from_terminal)) "yes" else
               "no (run by a program, for example an agent or a script)"))
  }
}
files_to_open <- c(
  file.path(runs$audit, "quality_report.md"),
  file.path(runs$audit, "cleaning_decision.md"),
  if (cleaning_matches) file.path(runs$cleaning, "cleaning_report.md")
)
files_to_open <- files_to_open[file.exists(files_to_open)]

if (!agent_may_see_summaries(access)) {
  emit(c(lines, "", "## Files to open", paste0("- ", files_to_open)))
  quit(save = "no")
}

# --- Audit -----------------------------------------------------------------
summary <- fread(file.path(runs$audit, "quality_summary.csv"))
dataset <- fread(file.path(runs$audit, "dataset_summary.csv"))
lines <- c(lines, "", "## Audit",
  paste0("Rows: ", suppress_count(dataset$rows, k),
         "; participants with a valid identifier: ", suppress_count(dataset$valid_participants, k)),
  paste0("Overall status: ", dataset$quality_status),
  paste0("Device profile: ", dataset$device_profile_id, " (", dataset$device_verification_status, ")"),
  paste0("Entries: ", sum(summary$execution_coverage == "full"), " checked in full, ",
         sum(summary$execution_coverage == "partial"), " in part, ",
         sum(summary$execution_coverage == "not_executed"), " not checked"))
found <- summary[finding_count > 0 | result_status %in% c("failed", "warning")]
# Entries whose findings, readings and participants are too close to show
# (counts_too_close): their readings stay withheld wherever they appear,
# in the plan and in the cleaning counts too.
close_rules <- summary$rule_id[counts_too_close(summary$finding_count, summary$affected_records,
                                                summary$affected_participants, k)]
if (nrow(found)) {
  lines <- c(lines, "", "Entries with findings or warnings:", "",
    "| Entry | Result | Coverage | Findings | Readings | % of readings | Participants |",
    "|---|---|---|---:|---:|---:|---:|",
    {
      # Findings minus participants (or readings) would otherwise give a
      # small count: withhold findings, readings and their percentage.
      close <- counts_too_close(found$finding_count, found$affected_records,
                                found$affected_participants, k)
      sprintf("| %s %s | %s | %s | %s | %s | %s | %s |",
        found$rule_id, found$label, found$result_status, found$execution_coverage,
        ifelse(close, "withheld", suppress_count(found$finding_count, k)),
        ifelse(close, "withheld", suppress_count(found$affected_records, k)),
        ifelse(close, "withheld", suppress_pct(found$affected_record_pct, found$affected_records, k)),
        suppress_count(found$affected_participants, k))
    })
}
not_run <- summary[execution_coverage == "not_executed"]
if (nrow(not_run)) {
  lines <- c(lines, "", "Entries not checked, and why:",
    sprintf("- %s: %s", not_run$rule_id, suppress_counts_in_text(not_run$status_reason, k)))
}

# --- Decision ----------------------------------------------------------------
decision_path <- file.path(runs$audit, "cleaning_decision.yaml")
if (file.exists(decision_path)) {
  decision <- yaml::read_yaml(decision_path)
  lines <- c(lines, "", "## Cleaning decision", paste0("Verdict: ", decision$verdict),
             paste0("Policy approval status: ", decision$policy$approval_status %||% "NA"))
  if (length(decision$plan)) {
    lines <- c(lines, "", "Plan (applied only after approval):", "",
      "| Entry | Action | Readings to exclude |", "|---|---|---:|",
      vapply(decision$plan, function(item) sprintf("| %s | %s | %s |",
        item$rule_id, item$action,
        if (item$rule_id %in% close_rules) "withheld" else
          suppress_count(item$planned_excluded_records %||% 0, k)), character(1)))
  }
  if (length(decision$human_review_items)) {
    lines <- c(lines, "", "Items for a person to decide:",
      vapply(decision$human_review_items, function(item) {
        # Details are left out: they can quote values; the person reads them
        # in cleaning_decision.md.
        sprintf("- %s: %s%s", item$rule_id, suppress_counts_in_text(item$reason, k),
                if (length(item$details)) " (details in cleaning_decision.md)" else "")
      }, character(1)))
  }
  if (length(decision$blockers)) {
    lines <- c(lines, "", "Blockers:", paste0("- ", suppress_counts_in_text(unlist(decision$blockers), k)))
  }
}

# --- Cleaning ----------------------------------------------------------------
if (cleaning_matches) {
  manifest <- yaml::read_yaml(file.path(runs$cleaning, "cleaning_manifest.yaml"))
  r <- manifest$reconciliation
  lines <- c(lines, "", "## Cleaning", paste0("Status: ", manifest$status %||% "NA"))
  if (!is.null(r)) {
    parts <- r$per_rule_primary_attribution %||% list()
    part_counts <- vapply(parts, function(x) as.numeric(x$excluded_records %||% 0), numeric(1))
    excluded <- as.numeric(r$rows_excluded %||% 0)
    # A count below min_cell is hidden, and so are the totals it could be
    # worked out from: rows in - retained = excluded, and excluded minus the
    # other entries gives the hidden entry.
    small <- function(x) x > 0 & x < k
    # A reading matched by two entries is excluded under the first; the plan
    # counts it under both. Planned minus attributed is then the overlap,
    # which must not be a small count either.
    planned <- vapply(parts, function(x) {
      hit <- Filter(function(item) identical(item$rule_id, x$rule_id),
                    if (exists("decision")) decision$plan %||% list() else list())
      if (length(hit)) as.numeric(hit[[1]]$planned_excluded_records %||% NA) else NA_real_
    }, numeric(1))
    overlap_small <- (!is.na(planned) & small(planned - part_counts)) |
      vapply(parts, function(x) x$rule_id %in% close_rules, logical(1))
    part_hidden <- small(part_counts) | overlap_small
    hide_totals <- small(excluded) || any(part_hidden)
    withheld <- paste0("withheld (it would reveal a count below ", k, ")")
    lines <- c(lines,
      paste0("Rows in: ", suppress_count(r$rows_in, k),
             "; retained: ", if (hide_totals) withheld else suppress_count(r$rows_retained, k),
             "; excluded: ", if (hide_totals) withheld else suppress_count(excluded, k),
             "; standardized: ", suppress_count(r$rows_standardized, k)),
      "Excluded, by the first entry that matched:",
      vapply(seq_along(parts), function(i)
        sprintf("- %s: %s", parts[[i]]$rule_id,
                if (overlap_small[[i]]) "withheld" else suppress_count(parts[[i]]$excluded_records, k)),
        character(1)))
  }
  if (!is.null(manifest$participants_over_limit)) {
    lines <- c(lines, paste0("Participants over the burden limit: ",
                             suppress_count(manifest$participants_over_limit, k)))
  }
  verification <- file.path(runs$cleaning, "verification", "latest_run.yaml")
  if (file.exists(verification)) {
    vdir <- yaml::read_yaml(verification)$output_directory
    vds <- fread(file.path(vdir, "dataset_summary.csv"))
    lines <- c(lines, paste0("Re-audit of the cleaned copy: ", vds$quality_status))
  }
}
emit(c(lines, "", "## Files to open", paste0("- ", files_to_open)))
