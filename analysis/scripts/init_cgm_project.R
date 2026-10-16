#!/usr/bin/env Rscript

# Step 1 of the agent-guided workflow (docs/AGENT_WORKFLOW.md): create a
# project folder outside the repository, with
#   analyst_intake.csv   the intake template, answers left blank except the
#                        output folder
#   agent_access.yaml    what a coding agent may be shown (level none)
#   results/             where the audit and cleaning write
# Existing files are never overwritten. Reads no data.
#
# Usage:
#   Rscript analysis/scripts/init_cgm_project.R PROJECT_DIR
#
# The access level is always written as none. Only the user raises it, by
# editing agent_access.yaml (see the comments in that file).

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
repo_root <- normalizePath(file.path(analysis_root, ".."))
source(file.path(analysis_root, "R", "agent_view.R"))

arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 1L || startsWith(arguments[[1]], "-")) {
  stop("Usage: Rscript analysis/scripts/init_cgm_project.R PROJECT_DIR", call. = FALSE)
}
project_dir <- path.expand(arguments[[1]])
assert_outside_repository(project_dir, repo_root)
dir.create(file.path(project_dir, "results"), recursive = TRUE, showWarnings = FALSE)
project_dir <- normalizePath(project_dir)

written <- character()
kept <- character()

intake_path <- file.path(project_dir, "analyst_intake.csv")
if (file.exists(intake_path)) {
  kept <- c(kept, "analyst_intake.csv")
} else {
  template <- utils::read.csv(
    file.path(repo_root, "examples", "synthetic_setup", "analyst_intake.csv"),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  template$answer <- ""
  template$answer[template$field == "output_directory"] <- "results"
  # The folder name as the project name; the user can change it.
  template$answer[template$field == "project_name"] <- basename(project_dir)
  utils::write.csv(template, intake_path, row.names = FALSE, na = "")
  written <- c(written, "analyst_intake.csv")
}

access_path <- file.path(project_dir, AGENT_ACCESS_FILE)
if (file.exists(access_path)) {
  kept <- c(kept, AGENT_ACCESS_FILE)
} else {
  writeLines(c(
    "# What a coding agent may be shown about these data (docs/AGENT_WORKFLOW.md).",
    "# Only you change this file; the agent settings do not let the agent edit it.",
    "#",
    "# ai_use: unconfirmed  the agent stops before reading anything (default)",
    "#         allowed      the data steward, or the data use terms, allow the AI",
    "#                      service you use with these data. Even at level none it",
    "#                      sees column names, paths and your answers.",
    "#         not_allowed  do not use the agent; follow docs/RUN_ON_YOUR_DATA.md",
    "#",
    "# level: none       the agent sees nothing derived from the data (default)",
    "#        summaries  shapes and counts, small counts hidden, no identifiers;",
    "#                   only after the data steward has confirmed that summaries",
    "#                   of these data may be shown to the AI service you use:",
    "#                   write their name in confirmed_by and the date",
    "#        records    everything, including example cases; synthetic data only",
    "#                   (set dataset_type: synthetic)",
    "# min_cell: counts from 1 to min_cell - 1 are shown as a band, never exactly",
    yaml::as.yaml(agent_access_template())
  ), access_path)
  written <- c(written, AGENT_ACCESS_FILE)
}

emit(c(
  "# Project folder",
  paste0("Folder: ", project_dir),
  if (length(written)) paste0("Written: ", paste(written, collapse = ", ")),
  if (length(kept)) paste0("Already there, left unchanged: ", paste(kept, collapse = ", ")),
  "",
  "Next:",
  paste0("0. In ", AGENT_ACCESS_FILE, ", set ai_use: allowed only if these data may be used"),
  "   with this AI service; otherwise the agent stops, and docs/RUN_ON_YOUR_DATA.md",
  "   gives the same steps without it.",
  "1. Put the data in this folder as Parquet: one file (for example cgm.parquet)",
  "   or a folder of .parquet files. A CSV can be converted in R with",
  "   arrow::write_parquet(read.csv(\"my_cgm.csv\"), \"cgm.parquet\").",
  "2. Make sure this folder is in storage approved for these data.",
  paste0("3. Read ", AGENT_ACCESS_FILE, ": it says what the agent may see. It starts at none."),
  "4. Describe the data for the intake:",
  paste0("   Rscript analysis/scripts/describe_cgm_source.R \"", project_dir, "\"")
))
