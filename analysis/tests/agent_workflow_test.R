#!/usr/bin/env Rscript

# The agent-guided workflow (docs/AGENT_WORKFLOW.md), run end to end on
# synthetic data with planted identifiers, dates and small counts, in both
# audit engines. The test fails if anything printed for the agent shows a
# participant identifier, a planted date or value, or a count from 1 to 10,
# at a level that does not allow it; and it checks the approval record.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
repo_root <- normalizePath(file.path(analysis_root, ".."))
suppressPackageStartupMessages({library(arrow); library(data.table)})
rscript <- file.path(R.home("bin"), "Rscript")
`%||%` <- function(x, y) if (is.null(x)) y else x

run <- function(script, args) {
  out <- suppressWarnings(system2(rscript,
    shQuote(c(file.path(analysis_root, "scripts", script), args)),
    # No terminal on standard input, as for a coding agent, even when the
    # test itself is run from a terminal.
    stdout = TRUE, stderr = TRUE,
    stdin = if (.Platform$OS.type == "windows") "NUL" else "/dev/null"))
  list(text = paste(out, collapse = "\n"), status = attr(out, "status") %||% 0L)
}
failures <- character()
check <- function(label, ok) {
  cat(sprintf("  [%s] %s\n", if (isTRUE(ok)) "ok" else "FAIL", label))
  if (!isTRUE(ok)) failures <<- c(failures, label)
}

# Planted values that must never reach the agent below level records.
ids <- sprintf("ZQX-PRIVATE-%02d", 1:12)
planted_date <- "2031-07-04"
id_pattern <- "ZQX-PRIVATE"
# The row count (3,603), not the same digits inside a time stamp or a
# temporary folder name in a printed path.
row_count_pattern <- "(?<![0-9A-Za-z])3,?603(?![0-9A-Za-z])"
has_row_count <- function(text) grepl(row_count_pattern, text, perl = TRUE)
no_leak <- function(text) !grepl(id_pattern, text) && !grepl(planted_date, text, fixed = TRUE)

make_data <- function(path) {
  slots <- seq(as.POSIXct(paste(planted_date, "00:00:00"), tz = "UTC"), by = "5 min", length.out = 300)
  set.seed(20261014)
  d <- rbindlist(lapply(seq_along(ids), function(i) data.table(
    person_key = ids[[i]],
    reading_time_utc = format(slots, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    glucose_value = as.character(round(120 + 10 * i + 25 * sin(seq_along(slots) / 9) + rnorm(300, 0, 4))),
    glucose_original = NA_character_, glucose_censor = "none")))
  d[, glucose_original := glucose_value]
  # 3 exact duplicates (a small count) and 12 out-of-range values.
  d <- rbind(d, d[person_key == ids[[1]]][c(10, 20, 30)])
  d[person_key %in% ids & reading_time_utc == format(slots[[50]], "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    `:=`(glucose_value = "900", glucose_original = "900")]
  write_parquet(d, path)
}

set_access <- function(project, level, dataset_type = "real", confirmed_by = "", ai_use = "allowed") {
  yaml::write_yaml(list(agent_access = list(ai_use = ai_use, level = level, dataset_type = dataset_type,
    confirmed_by = confirmed_by, confirmed_on = "", min_cell = 11L)),
    file.path(project, "agent_access.yaml"))
}

for (engine in strsplit(Sys.getenv("AGENT_TEST_ENGINES", "in_memory,partitioned_hash"), ",")[[1]]) {
  cat("\n== engine:", engine, "\n")
  project <- file.path(tempdir(), paste0("agent-project-", engine))
  unlink(project, recursive = TRUE)

  cat("Step 1: project folder\n")
  r <- run("init_cgm_project.R", project)
  check("init writes the intake and agent_access.yaml",
        r$status == 0 && file.exists(file.path(project, "analyst_intake.csv")) &&
          file.exists(file.path(project, "agent_access.yaml")))
  access <- yaml::read_yaml(file.path(project, "agent_access.yaml"))$agent_access
  check("init starts at level none", identical(access$level, "none"))
  check("init refuses a folder inside the repository",
        run("init_cgm_project.R", file.path(repo_root, "tmp-project"))$status != 0)
  check("init starts with ai_use unconfirmed", identical(access$ai_use, "unconfirmed"))
  make_data(file.path(project, "cgm.parquet"))

  cat("Step 0: may the data be used with an AI service\n")
  # Until the user sets ai_use: allowed, every agent script stops (exit 6)
  # before reading anything, whatever the level.
  for (script in list(list("describe_cgm_source.R", project),
                      list("run_for_agent.R", c(project, "profile")),
                      list("summarize_run_for_agent.R", project),
                      list("query_flagged_cases.R", c(project, "--rule", "VALUE-004")),
                      list("show_flagged_cases.R", c(project, "--rule", "VALUE-004", "--no-open")))) {
    r <- run(script[[1]], script[[2]])
    check(paste0(script[[1]], " stops while ai_use is unconfirmed"),
          r$status == 6 && grepl("ai_use: unconfirmed", r$text) && !grepl("reading_time_utc", r$text))
  }
  check("nothing was written while ai_use was unconfirmed",
        !file.exists(file.path(project, "source_description.yaml")))
  set_access(project, "summaries", confirmed_by = "Test Steward", ai_use = "not_allowed")
  r <- run("describe_cgm_source.R", project)
  check("ai_use not_allowed stops even at level summaries", r$status == 6 && grepl("may not be used", r$text))
  set_access(project, "records", dataset_type = "synthetic", ai_use = "unconfirmed")
  check("synthetic data also stop until ai_use is allowed", run("describe_cgm_source.R", project)$status == 6)
  set_access(project, "none")

  cat("Step 2: describe the source\n")
  r <- run("describe_cgm_source.R", project)
  check("level none: describe prints no column name", r$status == 0 && !grepl("reading_time_utc", r$text))
  desc_text <- paste(readLines(file.path(project, "source_description.yaml")), collapse = "\n")
  check("the description file holds no identifier or planted date", no_leak(desc_text))
  check("the description file gives the time shape", grepl("9999-99-99T99:99:99Z", desc_text, fixed = TRUE))
  set_access(project, "summaries", confirmed_by = "Test Steward")
  r <- run("describe_cgm_source.R", project)
  check("level summaries: describe prints the shapes, no identifier or date",
        grepl("reading_time_utc", r$text) && no_leak(r$text))
  set_access(project, "summaries")
  r <- run("describe_cgm_source.R", project)
  check("summaries without confirmed_by is lowered to none",
        grepl("Agent access level: none", r$text) && !grepl("reading_time_utc", r$text))

  # The user's confirmed intake answers.
  intake <- read.csv(file.path(project, "analyst_intake.csv"), stringsAsFactors = FALSE)
  answers <- c(project_name = "agent_test", input_path = "cgm.parquet",
    patient_id_column = "person_key", timestamp_column = "reading_time_utc",
    glucose_column = "glucose_value", glucose_original_column = "glucose_original",
    glucose_censor_column = "glucose_censor", system_time_column = "", glucose_unit = "mg/dL",
    timezone = "UTC", timestamp_semantics = "offset_aware_instant",
    source_template = "Synthetic training fixture modeled on AI-READI v3 / Dexcom G6",
    output_directory = "results", protected_output_confirmed = "yes")
  # The project folder as input_path would read results/ as data next time.
  intake$answer <- unname(replace(answers, "input_path", ".")[intake$field])
  write.csv(intake, file.path(project, "analyst_intake.csv"), row.names = FALSE, na = "")
  r <- run("run_for_agent.R", c(project, "profile"))
  check("an input folder that holds the results folder is refused",
        r$status != 0 && !file.exists(file.path(project, "dataset_profile.generated.yaml")))
  intake$answer <- unname(answers[intake$field])
  write.csv(intake, file.path(project, "analyst_intake.csv"), row.names = FALSE, na = "")
  set_access(project, "none")
  r <- run("run_for_agent.R", c(project, "profile"))
  check("profile generated through run_for_agent.R", r$status == 0 &&
          file.exists(file.path(project, "dataset_profile.generated.yaml")))
  check("level none: the generator's counts stay in the log", !has_row_count(r$text) &&
          has_row_count(paste(readLines(tail(sort(list.files(file.path(project, "agent_logs"), "^profile_", full.names = TRUE)), 1)), collapse = "\n")))
  profile_path <- file.path(project, "dataset_profile.generated.yaml")
  profile <- yaml::read_yaml(profile_path)
  profile$execution$engine <- engine
  if (identical(engine, "partitioned_hash")) {
    profile$execution <- utils::modifyList(profile$execution, list(
      batch_size = 1000L, max_rows_per_bucket = 100000L, input_fingerprint = "md5",
      keep_staging = FALSE, protected_output_confirmed = TRUE,
      staging_storage_multiplier = 3, output_storage_multiplier = 1))
  }
  yaml::write_yaml(profile, profile_path)

  cat("Step 3: audit and decide\n")
  set_access(project, "none")
  r <- run("run_for_agent.R", c(project, "audit"))
  if (r$status != 3) cat(tail(strsplit(r$text, "\n")[[1]], 25), sep = "\n")
  check("stops for human review (exit 3)", r$status == 3)
  check("level none: the audit's console counts stay in the log",
        !grepl("Issue rows|Valid participants", r$text) && !has_row_count(r$text) && no_leak(r$text))
  check("run_for_agent.R refuses anything but profile or audit",
        run("run_for_agent.R", c(project, "audit", "--approved-by", "X"))$status != 0)
  check("level none: exit status shown, no counts or entries",
        grepl("Exit status: 3", r$text) && !grepl("DUP-001", r$text) && no_leak(r$text))
  set_access(project, "summaries", confirmed_by = "Test Steward")
  r <- run("summarize_run_for_agent.R", project)
  check("level summaries: findings shown without identifiers or dates", grepl("VALUE-004", r$text) && no_leak(r$text))
  dup_line <- grep("^\\| DUP-001 [A-Z]", strsplit(r$text, "\n")[[1]], value = TRUE)
  # 3 duplicates in one participant: findings minus participants would be a
  # small count, so findings and readings are withheld and participants 1-10.
  check("the 3 duplicate findings are withheld, never shown as 3",
        length(dup_line) == 1 && grepl("\\| withheld \\| withheld \\| withheld \\| 1-10 \\|$", dup_line) &&
          !grepl("\\| 3 \\|", dup_line))
  value_line <- grep("^\\| VALUE-004 [A-Z]", strsplit(r$text, "\n")[[1]], value = TRUE)
  check("the 12 out-of-range readings are shown as 12", length(value_line) == 1 && grepl("\\| 12 \\|", value_line))

  cat("Step 4: review\n")
  r <- run("query_flagged_cases.R", c(project, "--rule", "VALUE-004"))
  check("query at summaries: counts, no identifiers or dates", r$status == 0 && grepl("participants: 12", r$text) && no_leak(r$text))
  r <- run("show_flagged_cases.R", c(project, "--rule", "VALUE-004", "--n", "2", "--no-open"))
  page <- list.files(file.path(project, "review"), "^cases_VALUE-004_.*html$", full.names = TRUE)
  check("cases page written locally, with the identifiers for the person", length(page) == 1 &&
          grepl(id_pattern, paste(readLines(page[[1]]), collapse = "")))
  check("cases at summaries: only the path and counts are printed", no_leak(r$text))
  set_access(project, "none")
  r <- run("query_flagged_cases.R", c(project, "--rule", "VALUE-004"))
  check("query at none prints no count", !grepl("participants:", r$text) && no_leak(r$text))
  set_access(project, "records", dataset_type = "real", confirmed_by = "Test Steward")
  r <- run("show_flagged_cases.R", c(project, "--rule", "VALUE-004", "--n", "1", "--no-open"))
  check("records on real data is lowered: no identifiers printed", no_leak(r$text))
  set_access(project, "records", dataset_type = "synthetic")
  r <- run("show_flagged_cases.R", c(project, "--rule", "VALUE-004", "--n", "1", "--no-open"))
  check("records on synthetic data prints the case", grepl(id_pattern, r$text))

  cat("Steps 5 and 6: approval and cleaning\n")
  r <- run("audit_decide_clean.R", c(profile_path, "--approved-by", "Test Approver", "--approval-note", "test"))
  check("approved run cleans and verifies (exit 0)", r$status == 0)
  runs_pointer <- yaml::read_yaml(file.path(project, "results", "latest_run.yaml"))$output_directory
  pipeline <- yaml::read_yaml(file.path(runs_pointer, "pipeline_summary.yaml"))
  check("approver recorded", identical(pipeline$approval$approved_by, "Test Approver"))
  check("a run without a terminal is recorded as such", identical(pipeline$approval$approval_from_terminal, FALSE))
  packet <- paste(c(readLines(file.path(runs_pointer, "cleaning_decision.md")),
                    readLines(file.path(runs_pointer, "cleaning_decision.yaml"))), collapse = "\n")
  check("the review packet names no participant", !grepl(id_pattern, packet))

  cat("Step 7: results\n")
  set_access(project, "summaries", confirmed_by = "Test Steward")
  r <- run("summarize_run_for_agent.R", project)
  check("cleaning summary shown without identifiers",
        grepl("## Cleaning", r$text) && grepl("Approval typed in a terminal: no", r$text) && no_leak(r$text))
  # 3 duplicates and 12 out-of-range readings excluded: the total (15) or the
  # retained count would reveal the hidden 3, so both are withheld.
  check("totals that would reveal a hidden count are withheld",
        grepl("retained: withheld", r$text) && grepl("excluded: withheld", r$text) &&
          !grepl("3,?588|excluded: 15", r$text))
  unlink(project, recursive = TRUE)
}

if (length(failures)) {
  cat("\nFailed:\n", paste0("- ", failures, collapse = "\n"), "\n")
  quit(save = "no", status = 1L)
}
cat("\nAll agent workflow tests passed.\n")
