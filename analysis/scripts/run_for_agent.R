#!/usr/bin/env Rscript

# Runs a pipeline step for a coding agent without showing it the step's
# console output, which reports row and participant counts and file paths
# whatever the project's access level (docs/AGENT_WORKFLOW.md).
#
# Usage:
#   Rscript analysis/scripts/run_for_agent.R PROJECT_DIR profile
#       generate_profile_from_intake.R on PROJECT_DIR/analyst_intake.csv
#   Rscript analysis/scripts/run_for_agent.R PROJECT_DIR audit
#       audit_decide_clean.R on PROJECT_DIR/dataset_profile.generated.yaml,
#       never with an approval: approval is the user's, in their terminal
#
# The full console output goes to PROJECT_DIR/agent_logs/STEP_TIME.log for
# the user. What is printed for the agent: the exit status and the log's
# path; for profile, at level summaries or records, also the generator's
# messages (column names, the footer row count, mapping errors); for audit,
# the summary of summarize_run_for_agent.R, which follows the access level.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "agent_view.R"))

arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 2L || !arguments[[2]] %in% c("profile", "audit")) {
  stop("Usage: Rscript analysis/scripts/run_for_agent.R PROJECT_DIR profile|audit\n",
       "Approval is not run here: the user runs audit_decide_clean.R --approved-by in their own terminal.",
       call. = FALSE)
}
project_dir <- normalizePath(path.expand(arguments[[1]]), mustWork = TRUE)
step <- arguments[[2]]
access <- read_agent_access(project_dir)
stop_unless_ai_use_allowed(access, "run_for_agent")
rscript <- file.path(R.home("bin"), "Rscript")

log_dir <- file.path(project_dir, "agent_logs")
dir.create(log_dir, showWarnings = FALSE)
log_path <- file.path(log_dir, sprintf("%s_%s.log", step, format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")))

target <- switch(step,
  profile = c(file.path(analysis_root, "scripts", "generate_profile_from_intake.R"),
              file.path(project_dir, "analyst_intake.csv")),
  audit = c(file.path(analysis_root, "scripts", "audit_decide_clean.R"),
            file.path(project_dir, "dataset_profile.generated.yaml"))
)
if (!file.exists(target[[2]])) {
  emit(c(agent_header(access, paste0("Step: ", step)),
         paste0("Missing: ", target[[2]], if (step == "audit") " (run the profile step first)" else "")))
  quit(save = "no", status = 1L)
}
status <- suppressWarnings(system2(rscript, shQuote(target), stdout = log_path, stderr = log_path))
status <- as.integer(status %||% 0L)

out <- c(agent_header(access, paste0("Step: ", step)),
         paste0("Exit status: ", status),
         paste0("Full output, for you to open: ", log_path))
if (step == "profile") {
  review_path <- file.path(project_dir, "intake_review.generated.yaml")
  if (status == 0L && file.exists(review_path)) {
    # The analyst's own answers and the settings chosen from them are shown
    # at every level; what was observed in the file (row and file counts,
    # column list) only where summaries are allowed.
    review <- yaml::read_yaml(review_path)
    keep <- c("status", "analyst_confirmed", "automatically_selected", "generated_profile", "review_warning")
    if (agent_may_see_summaries(access)) keep <- c(keep, "automatically_observed")
    for (field in intersect(c("parquet_files", "parquet_rows", "schema_variants"), names(review$automatically_observed))) {
      review$automatically_observed[[field]] <- suppress_count(review$automatically_observed[[field]], access$min_cell)
    }
    out <- c(out, "", "intake_review.generated.yaml (as this level allows):",
             yaml::as.yaml(review[intersect(names(review), keep)]))
  }
  errors <- file.path(project_dir, "intake_mapping_errors.generated.csv")
  if (agent_may_see_summaries(access) && status != 0L) {
    out <- c(out, "", "Output:", readLines(log_path, warn = FALSE))
    if (file.exists(errors) && file.mtime(errors) >= file.mtime(log_path) - 5) {
      # Only the column names: the file also names the source files, whose
      # names can be participant identifiers.
      missing_columns <- unique(unlist(strsplit(
        as.character(utils::read.csv(errors, stringsAsFactors = FALSE)$missing_columns), ";", fixed = TRUE)))
      out <- c(out, "", "Columns named in the intake but not found in the data:", paste0("- ", missing_columns))
    }
  } else if (status != 0L) {
    errors <- file.path(project_dir, "intake_mapping_errors.generated.csv")
    out <- c(out, if (file.exists(errors))
      paste0("A column named in the intake was not found; the list is in ", errors) else
      "The generator stopped; the reason is in the log.")
  }
  emit(out)
} else {
  emit(out)
  summary <- suppressWarnings(system2(rscript, shQuote(c(
    file.path(analysis_root, "scripts", "summarize_run_for_agent.R"), project_dir)),
    stdout = TRUE, stderr = TRUE))
  emit(c("", summary))
}
quit(save = "no", status = status)
