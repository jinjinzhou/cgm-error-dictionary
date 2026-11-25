#!/usr/bin/env Rscript

# Step 4 of the agent-guided workflow (docs/AGENT_WORKFLOW.md): answer
# questions about the findings of the latest audit with counts only.
#
# Usage:
#   Rscript analysis/scripts/query_flagged_cases.R PROJECT_DIR [--rule RULE_ID]
#
# Without --rule: for each entry with findings, the numbers of findings,
# readings and participants.
# With --rule: how the findings spread over participants (how many
# participants have 1, 2-5, 6-20, 21-100 or more than 100 findings), the
# readings involved, the hour of day (UTC) of the findings, and, where the
# finding records a numeric value, its 1st, 50th and 99th percentiles.
#
# Counts from 1 to min_cell - 1 are shown as a band. Where counts are parts
# of a total that is also printed (participants by number of findings,
# findings by hour), more counts are withheld when needed so that no hidden
# count can be worked out by subtraction (suppress_parts_of_total).
# Percentiles need at least min_cell values and are not shown for values
# that look like times. Nothing is printed at access level none.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "agent_view.R"))
suppressPackageStartupMessages({library(arrow); library(data.table)})

parsed <- parse_agent_arguments(commandArgs(trailingOnly = TRUE), "--rule")
if (length(parsed$positional) != 1L) {
  stop("Usage: Rscript analysis/scripts/query_flagged_cases.R PROJECT_DIR [--rule RULE_ID]", call. = FALSE)
}
project_dir <- normalizePath(path.expand(parsed$positional[[1]]), mustWork = TRUE)
access <- read_agent_access(project_dir)
stop_unless_ai_use_allowed(access, "query_flagged_cases")
k <- access$min_cell
runs <- locate_project_runs(project_dir)
header <- agent_header(access, "Findings, counted")
if (!agent_may_see_summaries(access)) {
  emit(c(header, paste0(
    "Counts are not shown at this level. To look at cases yourself, run ",
    "show_flagged_cases.R, or open quality_issues.parquet in the latest audit folder."
  )))
  quit(save = "no")
}
if (is.null(runs$audit)) {
  emit(c(header, "No audit has been run in this project yet."))
  quit(save = "no", status = 1L)
}
issues <- as.data.table(read_parquet(file.path(runs$audit, "quality_issues.parquet")))
has_participant <- !is.na(issues$patient_id) & nzchar(issues$patient_id)

if (is.null(parsed$options$rule)) {
  by_rule <- issues[, .(findings = .N, readings = sum(affected_record_count, na.rm = TRUE),
                        participants = uniqueN(patient_id[!is.na(patient_id) & nzchar(patient_id)])),
                    by = rule_id][order(rule_id)]
  close <- counts_too_close(by_rule$findings, by_rule$readings, by_rule$participants, k)
  emit(c(header, "", "| Entry | Findings | Readings | Participants |", "|---|---:|---:|---:|",
    sprintf("| %s | %s | %s | %s |", by_rule$rule_id,
            ifelse(close, "withheld", suppress_count(by_rule$findings, k)),
            ifelse(close, "withheld", suppress_count(by_rule$readings, k)),
            suppress_count(by_rule$participants, k))))
  quit(save = "no")
}

rule <- toupper(parsed$options$rule)
x <- issues[rule_id == rule]
if (!nrow(x)) {
  emit(c(header, paste0("The latest audit has no finding of ", rule, ".")))
  quit(save = "no")
}
per_participant <- x[!is.na(patient_id) & nzchar(patient_id), .N, by = patient_id]$N
# Findings with no participant identifier: if there are 1 to min_cell - 1 of
# them, the bands would let them be worked out from the number of findings,
# so the bands are not shown.
no_participant <- nrow(x) - sum(per_participant)
hide_bands <- no_participant > 0 && no_participant < k
n_readings <- sum(x$affected_record_count, na.rm = TRUE)
hide_totals <- counts_too_close(nrow(x), n_readings, length(per_participant), k)
bands <- cut(per_participant, c(0, 1, 5, 20, 100, Inf),
             labels = c("1", "2-5", "6-20", "21-100", "more than 100"))
band_counts <- table(factor(bands, levels = levels(bands)))
out <- c(header, "", paste0("## ", rule),
  paste0("Findings: ", if (hide_totals) "withheld" else suppress_count(nrow(x), k),
         "; readings involved: ", if (hide_totals) "withheld" else suppress_count(n_readings, k),
         "; participants: ", suppress_count(length(per_participant), k)),
  paste0("Scope of the findings: ", paste(unique(x$scope), collapse = ", ")),
  "", "Participants by number of findings:",
  if (hide_bands) "- withheld: some findings have no participant identifier" else
    sprintf("- %s finding(s): %s participants", names(band_counts),
            suppress_parts_of_total(as.numeric(band_counts), k)))
hours <- as.integer(format(x$timestamp[!is.na(x$timestamp)], "%H", tz = "UTC"))
if (length(hours)) {
  hour_counts <- table(factor(hours, levels = 0:23))
  out <- c(out, "", "Findings by hour of day (UTC):",
    paste(sprintf("%02d:%s", 0:23, suppress_parts_of_total(
      as.numeric(hour_counts), k, remainder = nrow(x) - sum(hour_counts),
      hide_total = hide_totals)), collapse = "  "))
}
values <- suppressWarnings(as.numeric(x$original_value))
values <- values[is.finite(values)]
if (looks_like_epoch_times(values)) {
  out <- c(out, "", "Recorded values: they look like times; not summarized.")
} else if (length(values) >= k) {
  q <- stats::quantile(values, c(0.01, 0.5, 0.99), names = FALSE)
  out <- c(out, "", sprintf("Recorded values: 1st percentile %.1f, median %.1f, 99th percentile %.1f",
                            q[[1]], q[[2]], q[[3]]))
} else if (length(values)) {
  out <- c(out, "", "Recorded values: fewer than min_cell numeric values; not summarized.")
}
emit(out)
