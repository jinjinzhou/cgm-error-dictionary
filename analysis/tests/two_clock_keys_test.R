#!/usr/bin/env Rscript

# Tests that the audit follows the dictionary when a second clock is mapped.
#
# Covers:
#   1. DUP-001 and VALUE-001 compare display time and system time: two
#      readings with the same display time but different system times are
#      neither an exact copy nor a conflict.
#   2. time.system_time_anchors_bins: false (a restarting transmitter
#      counter) keeps DUP-002 and skips DUP-003; with the default, the
#      restart is reported by DUP-003.
#   3. Both engines (in_memory and partitioned_hash) report the same counts,
#      and the counts equal the reference detectors' counts for every entry
#      both report (DUP-001, VALUE-001, DUP-002, DUP-003, TIME-004, BIN-001,
#      VALUE-005).
#   4. With a reviewer's approval, cleaning removes exactly the readings the
#      two-clock keys flag; the input file is unchanged.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_sequence_rules.R"))
source(file.path(analysis_root, "R", "reference_detectors.R"))
rscript_binary <- file.path(R.home("bin"), "Rscript")
test_root <- file.path(tempdir(), paste0("two-clock-keys-test-", Sys.getpid()))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

# P1: one day of readings every 5 minutes, both clocks in step, with
#   - an exact copy at 06:00 (same display time, system time and glucose):
#     one DUP-001 copy;
#   - at 07:00, a second reading with the same display time and glucose but a
#     system time 20 s later: not a copy under the dictionary's definition;
#   - at 08:00, two readings with the same display and system time and
#     different glucose: one VALUE-001 group of two;
#   - at 09:00, a second reading with the same display time, a different
#     glucose and a system time 20 s later: not a conflict.
# P2: the system clock is a counter that restarts at 12:00 (a new
#   transmitter), and at 03:00 one reading's system time is two hours off
#   (a DUP-002 conflict).
start <- as.POSIXct("2026-04-01 00:00:00", tz = "UTC")
day <- function(id, glucose_phase) {
  minutes <- seq(0, 1435, by = 5)
  data.table(
    patient_id = id,
    timestamp = start + 60 * minutes,
    system_time = start + 60 * minutes + 7,
    glucose = round(140 + 50 * sin(2 * pi * minutes / 300 + glucose_phase))
  )
}
p1 <- day("P1", 0)
at <- function(x, hh) x[timestamp == start + hh * 3600]
p1 <- rbind(
  p1,
  at(p1, 6),
  copy(at(p1, 7))[, system_time := system_time + 20],
  copy(at(p1, 8))[, glucose := glucose + 15],
  copy(at(p1, 9))[, `:=`(system_time = system_time + 20, glucose = glucose + 15)]
)
p2 <- day("P2", 1)
p2[timestamp >= start + 12 * 3600, system_time := start + (timestamp - (start + 12 * 3600)) + 7]
p2 <- rbind(p2, copy(at(p2, 3))[, `:=`(timestamp = timestamp + 60,
                                        system_time = system_time + 2 * 3600 + 60)])
observations <- rbind(p1, p2)
observations[, source_record_index := .I]

cat("Test 1: the reference detectors' counts on this fixture\n")
reference <- function(anchor) {
  out <- reference_detectors(
    observations[, .(patient_id, timestamp, system_time, glucose, source_row = source_record_index)],
    system_anchor = anchor
  )
  out[!grepl("^of these", what), .(records = sum(records, na.rm = TRUE)), by = entry]
}
reference_anchored <- reference(TRUE)
reference_counter <- reference(FALSE)
stopifnot(
  reference_counter[entry == "DUP-001", records] == 1,
  reference_counter[entry == "VALUE-001", records] == 2,
  reference_counter[entry == "DUP-002", records] > 0,
  reference_anchored[entry == "DUP-003", records] > 0
)

input_data <- observations[, .(
  person_key = patient_id,
  display_time = format(timestamp, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  device_time = format(system_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  glucose_value = as.character(glucose)
)]
write_fixture <- function(name, engine, anchors = NULL) {
  directory <- file.path(test_root, name)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  data_path <- file.path(directory, "observations.parquet")
  write_parquet(input_data, data_path)
  execution <- list(engine = engine, protected_output_confirmed = TRUE)
  if (identical(engine, "in_memory")) {
    execution$max_rows_in_memory <- 1000000
  } else {
    execution$batch_size <- 500
    execution$hash_buckets <- 16
    execution$max_rows_per_bucket <- 100000
    execution$input_fingerprint <- "md5"
    execution$keep_staging <- FALSE
  }
  time <- list(timezone = "UTC", timestamp_semantics = "offset_aware_instant")
  if (!is.null(anchors)) time$system_time_anchors_bins <- anchors
  profile <- list(
    project = name,
    input = list(path = "observations.parquet", format = "parquet"),
    columns = list(patient_id = "person_key", timestamp = "display_time",
                   glucose = "glucose_value", system_time = "device_time"),
    time = time,
    device = list(profile_id = "dexcom_g6_aireadi_v3"),
    glucose_unit = "mg/dL",
    profile = "conservative_cgm_v1",
    mode = "audit_only",
    output_directory = "results",
    execution = execution
  )
  profile_path <- file.path(directory, "dataset_profile.yaml")
  yaml::write_yaml(profile, profile_path)
  list(directory = directory, data_path = data_path, profile_path = profile_path)
}
run_script <- function(script, arguments) {
  suppressWarnings(system2(
    rscript_binary,
    shQuote(c(file.path(analysis_root, "scripts", script), arguments)),
    stdout = TRUE, stderr = TRUE
  ))
}
status_of <- function(output) attr(output, "status") %||% 0L
expect_status <- function(output, expected) {
  if (!identical(status_of(output), expected)) {
    cat(output, sep = "\n")
    stop("Expected exit status ", expected, ", got ", status_of(output), call. = FALSE)
  }
}
latest_run <- function(fixture) {
  yaml::read_yaml(file.path(fixture$directory, "results", "latest_run.yaml"))$output_directory
}
compared <- c("DUP-001", "VALUE-001", "DUP-002", "DUP-003", "TIME-004", "BIN-001", "VALUE-005")

cat("Test 2 and 3: both engines, with and without a clock that anchors bins\n")
summaries <- list()
for (anchors in list(NULL, FALSE)) {
  label <- if (is.null(anchors)) "anchored" else "counter"
  expected <- if (is.null(anchors)) reference_anchored else reference_counter
  for (engine in c("in_memory", "partitioned_hash")) {
    fixture <- write_fixture(paste(label, engine, sep = "_"), engine, anchors)
    expect_status(run_script("audit_cgm.R", fixture$profile_path), 0L)
    summary <- fread(file.path(latest_run(fixture), "quality_summary.csv"))
    audit_counts <- summary[rule_id %in% compared, .(entry = rule_id, audit = affected_records,
                                                     status = result_status)]
    check <- merge(audit_counts, expected, by = "entry", all.x = TRUE)
    if (identical(label, "counter")) {
      stopifnot(
        identical(summary[rule_id == "DUP-003", result_status], "skipped"),
        grepl("system_time_anchors_bins", summary[rule_id == "DUP-003", status_reason]),
        identical(summary[rule_id == "DUP-002", result_status], "warning")
      )
      check <- check[entry != "DUP-003"]
    } else {
      stopifnot(summary[rule_id == "DUP-003", affected_records] > 0)
    }
    if (!isTRUE(all(check$audit == check$records))) {
      print(check)
      stop("Audit and reference detectors disagree (", label, ", ", engine, ")", call. = FALSE)
    }
    stopifnot(
      summary[rule_id == "DUP-001", affected_records] == 1,
      summary[rule_id == "VALUE-001", affected_records] == 2,
      identical(summary[rule_id == "VALUE-001", execution_coverage], "full"),
      grepl("both compared", summary[rule_id == "DUP-001", status_reason])
    )
    summaries[[paste(label, engine)]] <- summary[rule_id %in% compared,
      .(rule_id, result_status, execution_coverage, finding_count, affected_records)]
  }
}
stopifnot(
  isTRUE(all.equal(summaries[["anchored in_memory"]], summaries[["anchored partitioned_hash"]],
                   check.attributes = FALSE)),
  isTRUE(all.equal(summaries[["counter in_memory"]], summaries[["counter partitioned_hash"]],
                   check.attributes = FALSE))
)

cat("Test 4: with a reviewer's approval, cleaning removes exactly the flagged readings\n")
fixture <- write_fixture("gate", "in_memory", FALSE)
input_md5 <- unname(tools::md5sum(fixture$data_path))
expect_status(run_script("audit_decide_clean.R", fixture$profile_path), 3L)
expect_status(run_script(
  "audit_decide_clean.R",
  c(fixture$profile_path, "--approved-by", "deterministic-test-suite")
), 0L)
cleaning_run <- list.files(file.path(fixture$directory, "results"),
                           pattern = "^cgm-cleaning-", full.names = TRUE)
stopifnot(length(cleaning_run) == 1L)
cleaned <- as.data.table(read_parquet(file.path(cleaning_run, "observations_cleaned.parquet")))
cleaning_log <- as.data.table(read_parquet(file.path(cleaning_run, "cleaning_log.parquet")))
excluded <- cleaning_log[disposition == "excluded"]
stopifnot(
  sum(excluded$rule_id == "DUP-001") == 1L,
  sum(excluded$rule_id == "VALUE-001") == 2L,
  nrow(excluded) == 3L,
  nrow(cleaned) == nrow(input_data) - 3L,
  identical(unname(tools::md5sum(fixture$data_path)), input_md5)
)

cat("All two-clock key tests passed.\n")
