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
#   3. query_flagged_cases.R: participants by number of findings and
#      findings by hour cannot be used to work out a hidden count, and
#      recorded values that are times get no percentiles.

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
check("one small count: the next smallest is withheld",
      identical(suppress_parts_of_total(c(12, 3, 0, 40)), c("withheld", "1-10", "0", "40")))
check("small counts that add up to min_cell: nothing more withheld",
      identical(suppress_parts_of_total(c(5, 7, 40)), c("1-10", "1-10", "40")))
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
  note = c(rep(NA_character_, 5), rep("x", n - 5))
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
      length(line_of(r$text, "fewer than min_cell values missing")) == 1)
check("the count next to a rare code is withheld",
      length(line_of(r$text, "EGV: withheld")) == 1 && !grepl("596", r$text))
check("the count next to a rare time shape is withheld",
      !grepl("'597'|: 597", r$text))

cat("3. query_flagged_cases.R\n")
results <- file.path(project, "results")
audit_run <- file.path(results, "run-1")
dir.create(audit_run, recursive = TRUE)
yaml::write_yaml(list(output_directory = "results"), file.path(project, "dataset_profile.generated.yaml"))
yaml::write_yaml(list(output_directory = audit_run), file.path(results, "latest_run.yaml"))
at_hour <- function(hour, k) as.POSIXct(start + hour * 3600 + seq_len(k), origin = "1970-01-01", tz = "UTC")
issues <- rbind(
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
        length(line_of(r$text, "^- 2-5 finding\\(s\\): 1-10")) == 1)
check("the hour next to the hidden one is withheld",
      grepl("05:withheld", r$text, fixed = TRUE) && grepl("08:1-10", r$text, fixed = TRUE))
r <- run("query_flagged_cases.R", c(project, "--rule", "TIME-003"))
check("recorded values that are times get no percentiles",
      grepl("they look like times", r$text, fixed = TRUE) && !grepl("percentile", r$text))

unlink(project, recursive = TRUE)
if (length(failures)) {
  cat("\nFAILED:\n", paste0("  - ", failures, "\n"), sep = "")
  quit(status = 1L)
}
cat("\nAll agent disclosure tests passed.\n")
