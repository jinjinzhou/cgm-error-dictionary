#!/usr/bin/env Rscript

# At access level summaries, describe_cgm_source.R, query_flagged_cases.R
# and run_for_agent.R may show counts and shapes, but never a single time,
# a value of an identifier-like column, or a count from 1 to min_cell - 1,
# whether printed or worked out by subtraction from other printed counts.
#
# Covers, on invented data:
#   1. suppress_parts_of_total() withholds more counts when the hidden ones
#      could be worked out from the total.
#   2. describe_cgm_source.R: numeric times (seconds since 1970) and a
#      serial number get no percentiles; the file count, a small number of
#      missing values, a rare code and a rare time shape cannot be worked
#      out.
#   3. query_flagged_cases.R: participants by number of findings, findings
#      by hour, and findings next to participants cannot be used to work out
#      a hidden count, and recorded values that are times get no percentiles.
#   4. summarize_run_for_agent.R: the plan next to the cleaning's per-entry
#      counts cannot be used to work out readings matched by two entries.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "agent_view.R"))
suppressPackageStartupMessages({library(arrow); library(data.table)})
rscript <- file.path(R.home("bin"), "Rscript")

failures <- character()
check <- function(label, ok) {
  cat(sprintf("  [%s] %s\n", if (isTRUE(ok)) "ok" else "FAIL", label))
  if (!isTRUE(ok)) failures <<- c(failures, label)
}
run <- function(script, args) {
  out <- suppressWarnings(system2(rscript,
    shQuote(c(file.path(analysis_root, "scripts", script), args)),
    stdout = TRUE, stderr = TRUE,
    stdin = if (.Platform$OS.type == "windows") "NUL" else "/dev/null"))
  list(text = paste(out, collapse = "\n"), status = attr(out, "status") %||% 0L)
}
line_of <- function(text, pattern) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  lines[grepl(pattern, lines)]
}

cat("1. Counts that are parts of a printed total\n")
check("no small count: nothing withheld",
      identical(suppress_parts_of_total(c(12, 15, 0)), c("12", "15", "0")))
check("one small count: it and the next smallest are withheld, with one label",
      identical(suppress_parts_of_total(c(12, 3, 0, 40)), c("withheld", "withheld", "0", "40")))
check("small counts that add up to min_cell: nothing more withheld",
      identical(suppress_parts_of_total(c(5, 7, 40)), c("withheld", "withheld", "40")))
check("a glucose column is not taken for an identifier, a serial number is",
      !looks_like_identifier_column("Sensor Glucose (mg/dL)") &&
        !looks_like_identifier_column("sensor_glucose") && looks_like_identifier_column("serial_number"))
check("an unlisted small remainder: the smallest shown count is withheld",
      identical(suppress_parts_of_total(c(596), remainder = 4), "withheld"))

project <- file.path(tempdir(), "agent-disclosure-test")
unlink(project, recursive = TRUE)
dir.create(project)
yaml::write_yaml(list(agent_access = list(ai_use = "allowed", level = "summaries",
  dataset_type = "real", confirmed_by = "Test Steward", confirmed_on = "", min_cell = 11L)),
  file.path(project, "agent_access.yaml"))

cat("2. describe_cgm_source.R\n")
set.seed(20261111)
n <- 600
start <- as.numeric(as.POSIXct("2031-07-04 00:00:00", tz = "UTC"))
d <- data.table(
  person_key = sprintf("ZQX-PRIVATE-%02d", rep(1:30, length.out = n)),
  reading_epoch = start + seq_len(n) * 300,
  serial_number = 1234567890 + rep(1:30, length.out = n),
  glucose = round(runif(n, 40, 400)),
  glucose_original = as.character(round(runif(n, 40, 400))),
  time_text = format(as.POSIXct(start + seq_len(n) * 300, origin = "1970-01-01", tz = "UTC"),
                     "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  record_kind = "EGV",
  note = c(rep(NA_character_, 5), rep("x", n - 5)),
  kind_with_missing = c(rep(NA_character_, 4), rep("EGV", n - 4)),
  text_time_with_missing = c(rep(NA_character_, 3), rep("2031-07-04T00:00:00Z", n - 3)),
  sensor = 10000000 + rep(1:30, length.out = n),
  dt = 20310704 + 0 * seq_len(n),
  clinician = rep(c("Smith", "Jones", "Garcia"), length.out = n),
  mixed_value = c(round(runif(n - 40, 40, 400)), start + seq_len(40)),
  glucose_fraction = c(rep(100.5, 3), round(runif(n - 3, 40, 400))),
  # 16 missing (a share that is printed) and 4 rare codes / 3 rare shapes.
  kind_many_missing = c(rep(NA_character_, 16), rep("Calibration", 4), rep("EGV", n - 20)),
  time_many_missing = c(rep(NA_character_, 16), rep("2031/07/04 00:05", 3),
                        rep("2031-07-04T00:00:00Z", n - 19))
)
d$glucose_original[1:15] <- "Low"
d$glucose_original[16:27] <- "High"
d$glucose_original[28:30] <- "Hi"
d$time_text[1:3] <- "2031/07/04 00:05"
d$record_kind[1:4] <- "Calibration"
write_parquet(d[1:300], file.path(project, "part-1.parquet"))
write_parquet(d[301:n], file.path(project, "part-2.parquet"))
r <- run("describe_cgm_source.R", project)
check("describe ran", r$status == 0)
check("no planted identifier, date or epoch time",
      !grepl("ZQX-PRIVATE|2031-07-04|2031/07/04|1\\.94[0-9]*e\\+09|194[0-9]{7}", r$text))
check("the serial number is not shown",
      !grepl("123456789|1\\.23[0-9]*e\\+09", r$text))
check("numeric times are named as times",
      length(line_of(r$text, "seconds since 1970")) == 1)
check("the file count is a band", length(line_of(r$text, "files: 1-10")) == 1)
check("five missing values are not shown as a share",
      length(line_of(r$text, "fewer than min_cell values missing")) >= 1)
check("the count next to a rare code is withheld",
      length(line_of(r$text, "EGV: withheld")) >= 1 && !grepl("596", r$text))
check("the count next to a rare time shape is withheld",
      !grepl("'597'|: 597", r$text))
check("missing values cannot be worked out from a code or shape count",
      !grepl("'596'|: 596|'597'|: 597", r$text))
check("a printed missing share does not let a rare code or shape be worked out",
      !grepl("'580'|: 580|'581'|: 581", r$text))
check("sensor numbers, YYYYMMDD dates and clinician names are not shown",
      !grepl("1\\.000000[0-9]e\\+07|10000001|2\\.0310704e\\+07|20310704|Smith|Jones|Garcia", r$text))
check("a column with some epoch times gets no percentiles",
      !grepl("1\\.94[0-9]*e\\+09|194[0-9]{7}", r$text))
check("three non-whole values are not shown as a share",
      length(line_of(r$text, "above 0 \\(fewer than min_cell values whole numbers\\)|below 1 \\(all but fewer than min_cell values whole numbers\\)")) >= 1 &&
        !grepl("share_whole_numbers: 0\\.995", r$text))

cat("3. query_flagged_cases.R\n")
results <- file.path(project, "results")
audit_run <- file.path(results, "run-1")
dir.create(audit_run, recursive = TRUE)
yaml::write_yaml(list(output_directory = "results"), file.path(project, "dataset_profile.generated.yaml"))
yaml::write_yaml(list(output_directory = audit_run), file.path(results, "latest_run.yaml"))
at_hour <- function(hour, k) as.POSIXct(start + hour * 3600 + seq_len(k), origin = "1970-01-01", tz = "UTC")
issues <- rbind(
  # 11 participants with one finding and 1 with two: findings minus
  # participants would be 1.
  data.table(rule_id = "DUP-003",
             patient_id = c(sprintf("R%02d", 1:11), rep("R99", 2)),
             affected_record_count = 1L, scope = "record",
             timestamp = at_hour(6, 13), original_value = NA_character_),
  # 11 participants with one finding and 1 with three: the withheld cells
  # must not be pinned down by their total.
  data.table(rule_id = "DUP-002",
             patient_id = c(sprintf("P%02d", 1:11), rep("P12", 3)),
             affected_record_count = 1L, scope = "record",
             timestamp = at_hour(3, 14), original_value = NA_character_),
  # 50 participants with one finding each, and 3 findings with no
  # participant identifier; 45 numeric values and 8 that are not.
  data.table(rule_id = "VALUE-004",
             patient_id = c(sprintf("Q%02d", 1:50), rep(NA_character_, 3)),
             affected_record_count = 1L, scope = "record",
             timestamp = at_hour(4, 53),
             original_value = c(as.character(round(runif(45, 500, 600))), rep("bad", 8))),
  # 12 participants with one finding and 3 with three: participants 15.
  data.table(rule_id = "DUP-001",
             patient_id = c(sprintf("P%02d", 1:12), rep(sprintf("P%02d", 13:15), each = 3)),
             affected_record_count = 1L, scope = "record",
             timestamp = c(at_hour(5, 12), at_hour(8, 9)), original_value = NA_character_),
  data.table(rule_id = "TIME-003", patient_id = sprintf("P%02d", 1:15), affected_record_count = 1L,
             scope = "record", timestamp = at_hour(10, 15),
             original_value = as.character(start + seq_len(15) * 300))
)
write_parquet(issues, file.path(audit_run, "quality_issues.parquet"))
r <- run("query_flagged_cases.R", c(project, "--rule", "DUP-001"))
check("query ran", r$status == 0 && length(line_of(r$text, "participants: 15")) == 1)
check("the band next to the hidden one is withheld",
      length(line_of(r$text, "^- 1 finding\\(s\\): withheld")) == 1 &&
        length(line_of(r$text, "^- 2-5 finding\\(s\\): withheld")) == 1)
check("the hour next to the hidden one is withheld",
      grepl("05:withheld", r$text, fixed = TRUE) && grepl("08:withheld", r$text, fixed = TRUE))
r <- run("query_flagged_cases.R", c(project, "--rule", "DUP-002"))
check("a small band and the band withheld with it carry the same label",
      length(line_of(r$text, "^- 1 finding\\(s\\): withheld")) == 1 &&
        length(line_of(r$text, "^- 2-5 finding\\(s\\): withheld")) == 1 && !grepl("1-10 participants", r$text))
r <- run("query_flagged_cases.R", c(project, "--rule", "VALUE-004"))
check("findings without a participant identifier: the bands are withheld",
      grepl("some findings have no participant identifier", r$text, fixed = TRUE) &&
        !grepl("^- 1 finding", r$text))
check("the number of numeric values is not printed",
      !grepl("45 values|\\(45", r$text))
r <- run("query_flagged_cases.R", c(project, "--rule", "DUP-003"))
check("findings minus participants would be small: findings and readings withheld",
      grepl("Findings: withheld; readings involved: withheld; participants: 12", r$text, fixed = TRUE) &&
        !grepl("06:13", r$text, fixed = TRUE))
# show_flagged_cases.R reads the source named in the profile.
cases_source <- data.table(
  pid = c(sprintf("R%02d", 1:11), rep("R99", 2)),
  ts = format(at_hour(6, 13), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), g = 100)
write_parquet(cases_source, file.path(project, "cases_source.parquet"))
yaml::write_yaml(list(output_directory = "results", input = list(path = "cases_source.parquet"),
                      columns = list(patient_id = "pid", timestamp = "ts", glucose = "g"),
                      time = list(timezone = "UTC")),
                 file.path(project, "dataset_profile.generated.yaml"))
r <- run("show_flagged_cases.R", c(project, "--rule", "DUP-003", "--no-open"))
check("show_flagged_cases.R does not print the number of findings",
      r$status == 0 && !grepl("\\b13\\b", r$text) && !grepl("tied to a participant", r$text))
r <- run("query_flagged_cases.R", project)
check("the same in the table of all entries",
      length(line_of(r$text, "^\\| DUP-003 \\| withheld \\| withheld \\| 12 \\|$")) == 1)
r <- run("query_flagged_cases.R", c(project, "--rule", "TIME-003"))
check("recorded values that are times get no percentiles",
      grepl("they look like times", r$text, fixed = TRUE) && !grepl("percentile", r$text))

cat("4. summarize_run_for_agent.R\n")
# 5 readings matched by DUP-001 and VALUE-001 are excluded under DUP-001
# only: planned 30 minus attributed 25 would show the overlap.
cleaning_run <- file.path(results, "clean-1")
dir.create(cleaning_run)
yaml::write_yaml(list(output_directory = cleaning_run), file.path(results, "latest_cleaning_run.yaml"))
fwrite(data.table(rows = 1000, valid_participants = 40, quality_status = "failed",
                  device_profile_id = "x", device_verification_status = "verified"),
       file.path(audit_run, "dataset_summary.csv"))
fwrite(data.table(rule_id = c("DUP-001", "VALUE-001"), label = c("a", "b"), result_status = "failed",
                  execution_coverage = "full", finding_count = c(50, 30), affected_records = c(50, 30),
                  affected_record_pct = c(5, 3), affected_participants = c(20, 15), status_reason = ""),
       file.path(audit_run, "quality_summary.csv"))
yaml::write_yaml(list(verdict = "human_review_required", policy = list(approval_status = "draft"),
  plan = list(list(rule_id = "DUP-001", action = "exclude", planned_excluded_records = 50),
              list(rule_id = "VALUE-001", action = "exclude", planned_excluded_records = 30))),
  file.path(audit_run, "cleaning_decision.yaml"))
yaml::write_yaml(list(exit_status = 0L, outcome = "completed", cleaning_run_directory = cleaning_run),
                 file.path(audit_run, "pipeline_summary.yaml"))
yaml::write_yaml(list(status = "completed", reconciliation = list(rows_in = 1000, rows_retained = 925,
  rows_excluded = 75, rows_standardized = 0, per_rule_primary_attribution = list(
    list(rule_id = "DUP-001", excluded_records = 50), list(rule_id = "VALUE-001", excluded_records = 25)))),
  file.path(cleaning_run, "cleaning_manifest.yaml"))
r <- run("summarize_run_for_agent.R", project)
check("summarize ran", r$status == 0 && grepl("## Cleaning", r$text, fixed = TRUE))
check("an overlap of 5 between plan and attribution is withheld, with the totals",
      grepl("- VALUE-001: withheld", r$text, fixed = TRUE) && !grepl("- VALUE-001: 25", r$text, fixed = TRUE) &&
        grepl("excluded: withheld", r$text, fixed = TRUE))

# VALUE-001: 43 findings and readings in 41 participants (too close to
# show); its plan and cleaning counts must not print the 43 either.
fwrite(data.table(rule_id = c("DUP-001", "VALUE-001"), label = c("a", "b"), result_status = "failed",
                  execution_coverage = "full", finding_count = c(50, 43), affected_records = c(50, 43),
                  affected_record_pct = c(5, 4.3), affected_participants = c(50, 41), status_reason = ""),
       file.path(audit_run, "quality_summary.csv"))
yaml::write_yaml(list(verdict = "human_review_required", policy = list(approval_status = "draft"),
  plan = list(list(rule_id = "DUP-001", action = "exclude", planned_excluded_records = 50),
              list(rule_id = "VALUE-001", action = "exclude", planned_excluded_records = 43))),
  file.path(audit_run, "cleaning_decision.yaml"))
yaml::write_yaml(list(status = "completed", reconciliation = list(rows_in = 1000, rows_retained = 907,
  rows_excluded = 93, rows_standardized = 0, per_rule_primary_attribution = list(
    list(rule_id = "DUP-001", excluded_records = 50), list(rule_id = "VALUE-001", excluded_records = 43)))),
  file.path(cleaning_run, "cleaning_manifest.yaml"))
r <- run("summarize_run_for_agent.R", project)
check("an entry withheld in the audit table stays withheld in the plan and the cleaning",
      !grepl("\\b43\\b|\\b93\\b|907", r$text) && grepl("| VALUE-001 | exclude | withheld |", r$text, fixed = TRUE))

unlink(project, recursive = TRUE)
if (length(failures)) {
  cat("\nFAILED:\n", paste0("  - ", failures, "\n"), sep = "")
  quit(status = 1L)
}
cat("\nAll agent disclosure tests passed.\n")
