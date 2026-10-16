#!/usr/bin/env Rscript

# Step 4 of the agent-guided workflow (docs/AGENT_WORKFLOW.md): show a person
# example cases of one dictionary entry, on their own computer.
#
# Usage:
#   Rscript analysis/scripts/show_flagged_cases.R PROJECT_DIR --rule RULE_ID
#           [--n 5] [--minutes 30] [--no-open]
#
# Takes the first N findings of RULE_ID in the latest audit (in order of
# participant and time), reads the participant's readings within --minutes
# of each finding from the audited input, and writes an HTML page in
# PROJECT_DIR/review/ with one table per case, the flagged readings marked.
# The page is opened in the default browser unless --no-open is given.
#
# The page holds participant identifiers, times and values, so it stays in
# the project folder, in protected storage. What is printed for the agent is
# only the path, and the number of cases at level summaries or records; at
# level records (synthetic data only) the cases are printed too.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "agent_view.R"))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
suppressPackageStartupMessages({library(arrow); library(data.table)})

parsed <- parse_agent_arguments(commandArgs(trailingOnly = TRUE),
                                c("--rule", "--n", "--minutes"), "--no-open")
if (length(parsed$positional) != 1L || is.null(parsed$options$rule)) {
  stop("Usage: Rscript analysis/scripts/show_flagged_cases.R PROJECT_DIR --rule RULE_ID [--n 5] [--minutes 30] [--no-open]",
       call. = FALSE)
}
project_dir <- normalizePath(path.expand(parsed$positional[[1]]), mustWork = TRUE)
rule <- toupper(parsed$options$rule)
n_cases <- as.integer(parsed$options$n %||% "5")
minutes <- as.numeric(parsed$options$minutes %||% "30")
access <- read_agent_access(project_dir)
stop_unless_ai_use_allowed(access, "show_flagged_cases")
runs <- locate_project_runs(project_dir)
header <- agent_header(access, paste0("Example cases of ", rule))
if (is.null(runs$audit)) {
  emit(c(header, "No audit has been run in this project yet."))
  quit(save = "no", status = 1L)
}

issues <- as.data.table(read_parquet(file.path(runs$audit, "quality_issues.parquet")))
issues <- issues[rule_id == rule & !is.na(patient_id) & nzchar(patient_id)]
if (!nrow(issues)) {
  emit(c(header, paste0("The latest audit has no finding of ", rule, " tied to a participant.")))
  quit(save = "no")
}
setorder(issues, patient_id, timestamp, na.last = TRUE)
cases <- head(unique(issues, by = c("patient_id", "timestamp")), n_cases)

# The audited input, read only for the participants of the chosen cases.
profile <- runs$profile
columns <- profile$columns
input <- profile$input$path
if (!grepl("^(/|~|[A-Za-z]:)", input)) input <- file.path(dirname(runs$profile_path), input)
input <- path.expand(input)
files <- if (dir.exists(input)) sort(list.files(input, "[.]parquet$", full.names = TRUE, recursive = TRUE)) else input
mapped <- unlist(columns, use.names = TRUE)
wanted <- unique(cases$patient_id)
data <- rbindlist(lapply(files, function(f) {
  part <- as.data.table(read_parquet(f))
  part <- part[, intersect(unname(mapped), names(part)), with = FALSE]
  part[trimws(as.character(get(columns$patient_id))) %in% wanted]
}), use.names = TRUE, fill = TRUE)
timezone <- profile$time$timezone %||% "UTC"
if (!nzchar(timezone) || identical(timezone, "unknown")) timezone <- "UTC"
data[, `.time_utc` := parse_cgm_timestamps(get(columns$timestamp), timezone)]
data[, `.participant` := trimws(as.character(get(columns$patient_id)))]

html_escape <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
fmt_time <- function(t) format(t, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
show_columns <- unique(unname(mapped[mapped %in% names(data)]))
case_tables <- list(); text_tables <- character()
for (i in seq_len(nrow(cases))) {
  case <- cases[i]
  rows <- data[`.participant` == case$patient_id]
  if (!is.na(case$timestamp)) {
    rows <- rows[!is.na(`.time_utc`) & abs(as.numeric(`.time_utc`) - as.numeric(case$timestamp)) <= minutes * 60]
    flagged <- !is.na(rows$`.time_utc`) & as.numeric(rows$`.time_utc`) == as.numeric(case$timestamp)
    where <- paste0("readings within ", minutes, " minutes of ", fmt_time(case$timestamp))
  } else {
    rows <- head(rows[order(`.time_utc`)], 20L)
    flagged <- rep(FALSE, nrow(rows))
    where <- "a finding about the whole participant; the first 20 readings"
  }
  setorder(rows, `.time_utc`, na.last = TRUE)
  body <- vapply(seq_len(nrow(rows)), function(j) {
    cells <- c(fmt_time(rows$`.time_utc`[j]), vapply(show_columns, function(cn) html_escape(rows[[cn]][j]), ""))
    sprintf("<tr%s><td>%s</td></tr>", if (flagged[j]) " class=\"flag\"" else "",
            paste(cells, collapse = "</td><td>"))
  }, "")
  case_tables[[i]] <- paste0(
    "<h2>Case ", i, ": participant ", html_escape(case$patient_id), "</h2>",
    "<p>", html_escape(case$reason), " Shown: ", html_escape(where),
    ". Marked rows have the flagged time.</p>",
    "<table><tr><th>time (UTC, as parsed)</th><th>", paste(html_escape(show_columns), collapse = "</th><th>"),
    "</th></tr>", paste(body, collapse = ""), "</table>")
  text_tables <- c(text_tables, paste0("Case ", i, ": ", case$patient_id, ", ", where),
    utils::capture.output(print(rows[, c(".time_utc", show_columns), with = FALSE], row.names = FALSE)), "")
}

review_dir <- file.path(project_dir, "review")
dir.create(review_dir, showWarnings = FALSE)
page <- file.path(review_dir, sprintf("cases_%s_%s.html", rule, format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")))
writeLines(c(
  "<!doctype html><html><head><meta charset=\"utf-8\"><title>", html_escape(rule), " cases</title>",
  "<style>body{font-family:sans-serif;margin:24px}table{border-collapse:collapse;margin-bottom:24px}",
  "td,th{border:1px solid #bbb;padding:3px 8px;font-size:13px}tr.flag{background:#ffe08a}</style></head><body>",
  paste0("<h1>", html_escape(rule), ": the first ", nrow(cases), " cases of the latest audit</h1>"),
  "<p>This page names participants. Keep it in protected storage and do not paste it into an AI conversation unless the data steward allows it.</p>",
  unlist(case_tables), "</body></html>"), page)

opened <- FALSE
if (!"no-open" %in% parsed$flags) {
  opener <- switch(Sys.info()[["sysname"]], Darwin = "open", Windows = NA, "xdg-open")
  if (identical(Sys.info()[["sysname"]], "Windows")) {
    opened <- isTRUE(tryCatch({ shell.exec(page); TRUE }, error = function(e) FALSE))
  } else if (nzchar(Sys.which(opener))) {
    opened <- identical(suppressWarnings(system2(opener, shQuote(page), stdout = FALSE, stderr = FALSE)), 0L)
  }
}
out <- c(header, paste0("Written: ", page),
         if (opened) "Opened in the browser." else "Open it in a browser.")
if (agent_may_see_summaries(access)) {
  out <- c(out, paste0("Cases on the page: up to ", n_cases,
                       "; findings of ", rule, " tied to a participant: ",
                       suppress_count(nrow(issues), access$min_cell)))
}
if (agent_may_see_records(access)) out <- c(out, "", text_tables)
emit(out)
