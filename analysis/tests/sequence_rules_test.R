#!/usr/bin/env Rscript

# Tests for the sequence-dependent rules run by both audit engines
# (analysis/R/cgm_sequence_rules.R): TIME-003, DUP-002, DUP-003, TIME-004,
# BIN-001 and VALUE-005.
#
# Covers:
#   1. The record-level detector gives the same counts as the reference
#      detectors (reference_detectors.R, used for the manuscript counts) on the
#      repository fixtures and on a two-clock data set.
#   2. End to end, both engines (in_memory and partitioned_hash) report the
#      same findings for every rule, with the expected counts.
#   3. The human-review gate is unchanged: without a reviewer's approval nothing is
#      cleaned, and with one only the approved automatic plan is applied. No
#      record flagged only by these rules is removed.
#   4. Without a mapped second clock, DUP-002 and DUP-003 are reported as not
#      executed rather than passed.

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
test_root <- Sys.getenv("SEQ_TEST_ROOT", file.path(tempdir(), paste0("sequence-rules-test-", Sys.getpid())))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

checklist <- yaml::read_yaml(file.path(analysis_root, "config", "cgm_quality_checklist.yaml"))
rule_by_id <- stats::setNames(checklist$rules, vapply(checklist$rules, `[[`, character(1), "id"))
parameters <- cgm_sequence_rule_parameters(rule_by_id, 39, 401)
rule_ids <- CGM_SEQUENCE_RULE_IDS

new_counts <- function(records) {
  result <- detect_cgm_sequence_rules(records, parameters, "source_record_index")
  vapply(rule_ids, function(id) sum(result$findings[[id]]$group_records), numeric(1))
}
reference_counts <- function(records) {
  input <- records[, .(patient_id, timestamp, glucose, source_row = source_order)]
  if ("system_time" %in% names(records)) input[, system_time := records$system_time]
  r <- reference_detectors(input)
  first <- function(id) r[entry == id][1L, records]
  counts <- c(
    "TIME-003" = first("TIME-003"),
    "DUP-002" = first("DUP-002"),
    "DUP-003" = first("DUP-003"),
    "TIME-004" = first("TIME-004"),
    "BIN-001" = first("BIN-001"),
    "VALUE-005" = r[entry == "VALUE-005", sum(records)]
  )
  counts[is.na(counts)] <- 0
  counts
}

cat("Test 1: record-level detector matches the reference detectors\n")
read_fixture <- function(file_name) {
  x <- fread(file.path(analysis_root, "tool_audit", "fixtures", file_name))[`Event Type` == "EGV"]
  token <- tolower(x[["Glucose Value (mg/dL)"]])
  data.table(
    patient_id = "A",
    timestamp = as.POSIXct(x[["Timestamp (YYYY-MM-DDThh:mm:ss)"]],
                           format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
    glucose = suppressWarnings(as.numeric(
      ifelse(token == "low", "39", ifelse(token == "high", "401", token))
    ))
  )[, `:=`(source_order = .I, source_record_index = .I)][]
}
fixture_expectations <- list(
  "F03_BIN-001_extra_record_in_bin.csv" = c("BIN-001" = 200),
  "F04_TIME-004_298_second_spacing.csv" = c("TIME-004" = 2),
  "F13_VALUE-005_isolated_cap_value.csv" = c("VALUE-005" = 10),
  "R0A_reference_person_A.csv" = c("TIME-004" = 0, "BIN-001" = 0, "VALUE-005" = 0)
)
for (file_name in names(fixture_expectations)) {
  records <- read_fixture(file_name)
  observed <- new_counts(records)
  if (!identical(unname(observed), unname(reference_counts(records)))) {
    stop("Detector and reference detectors disagree on ", file_name, call. = FALSE)
  }
  expected <- fixture_expectations[[file_name]]
  if (!identical(unname(observed[names(expected)]), unname(expected))) {
    stop("Unexpected counts on ", file_name, call. = FALSE)
  }
}

# A data set exercising every rule: five participants on a 5-minute device.
t0 <- as.POSIXct("2026-06-01 00:00:00", tz = "UTC")
slot <- function(k, offset) t0 + 300 * k + offset
base <- function(pid, offset, glucose = NULL) {
  k <- 0:287
  data.table(
    patient_id = pid,
    display = slot(k, offset),
    system = slot(k, offset),
    glucose = as.character(glucose %||% round(140 + 30 * sin(k / 10)))
  )
}
participant_a <- base("A", 17)                       # clean reference
participant_b <- rbind(
  base("B", 1),
  data.table(patient_id = "B", display = slot(100, 299), system = slot(100, 299), glucose = "150"),
  data.table(patient_id = "B", display = slot(200, 150), system = slot(200, 150), glucose = "151")
)                                                   # TIME-004 (+ BIN-001), BIN-001
participant_c <- base("C", 17, glucose = rep(180, 288))
participant_c[51, glucose := "Low"]                 # isolated: neighbours at 180
participant_c[151, glucose := "Low"]
participant_c[152, glucose := "70"]                 # supported: 70 within 60 of the 40 cap
participant_d <- base("D", 17)
participant_d <- participant_d[c(1:10, 12, 11, 13:288)]  # one reversal in source order
participant_e <- base("E", 17)
reupload <- participant_e[51:70]
reupload[, `:=`(display = display + 30, system = system + 3 * 86400)]
clock_change <- participant_e[101:112]
clock_change[, `:=`(display = display - 3600 + 40, system = system + 40)]
participant_e <- rbind(participant_e, reupload, clock_change)
bad_time <- data.table(patient_id = "A", display = as.POSIXct(NA), system = as.POSIXct(NA), glucose = "120")

sequence_data <- rbind(participant_a, participant_b, participant_c, participant_d,
                       participant_e, bad_time)
sequence_data[, source_order := .I]
# TIME-003 = 3: the reversal in D plus B's two extra readings, which were
# appended after B's last reading and so go back in time in source order.
expected_counts <- c(
  "TIME-003" = 3, "DUP-002" = 64, "DUP-003" = 24,
  "TIME-004" = 1, "BIN-001" = 4, "VALUE-005" = 1
)
two_clock_records <- sequence_data[, .(
  patient_id, timestamp = display, system_time = system,
  glucose = suppressWarnings(as.numeric(ifelse(glucose == "Low", "39", glucose))),
  source_order, source_record_index = source_order
)]
observed <- new_counts(two_clock_records)
stopifnot(
  identical(unname(observed), unname(expected_counts)),
  identical(unname(observed), unname(reference_counts(two_clock_records)))
)
one_clock <- new_counts(two_clock_records[, !"system_time"])
stopifnot(one_clock[["DUP-002"]] == 0, one_clock[["DUP-003"]] == 0)

cat("Test 2: both engines report the same findings end to end\n")
input_data <- sequence_data[, .(
  person_key = patient_id,
  display_time = ifelse(is.na(display), "not-a-time",
                        format(display, "%Y-%m-%dT%H:%M:%S", tz = "UTC")),
  system_time = ifelse(is.na(system), NA_character_,
                       format(system, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
  glucose_value = glucose
)]
write_fixture <- function(name, engine, map_system = TRUE) {
  directory <- file.path(test_root, name)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  data_path <- file.path(directory, "observations.parquet")
  write_parquet(input_data, data_path)
  columns <- list(patient_id = "person_key", timestamp = "display_time",
                  glucose = "glucose_value")
  if (map_system) columns$system_time <- "system_time"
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
  profile <- list(
    project = name,
    input = list(path = "observations.parquet", format = "parquet"),
    columns = columns,
    time = list(timezone = "UTC", timestamp_semantics = "offset_aware_instant"),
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

engine_summaries <- list()
engine_issues <- list()
for (engine in c("in_memory", "partitioned_hash")) {
  fixture <- write_fixture(paste0("engine_", engine), engine)
  expect_status(run_script("audit_cgm.R", fixture$profile_path), 0L)
  run_directory <- latest_run(fixture)
  summary <- fread(file.path(run_directory, "quality_summary.csv"))
  issues <- as.data.table(read_parquet(file.path(run_directory, "quality_issues.parquet")))
  for (id in rule_ids) {
    row <- summary[rule_id == id]
    if (!identical(as.numeric(row$affected_records), as.numeric(expected_counts[[id]]))) {
      stop(engine, ": ", id, " affected_records ", row$affected_records,
           ", expected ", expected_counts[[id]], call. = FALSE)
    }
    stopifnot(row$result_status %in% c("warning", "failed"))
  }
  stopifnot(!any(issues$action_applied))
  engine_summaries[[engine]] <- summary[rule_id %in% rule_ids,
    .(rule_id, result_status, finding_count, affected_records, affected_participants)]
  engine_issues[[engine]] <- issues[rule_id %in% rule_ids][order(rule_id, patient_id, timestamp),
    .(rule_id, patient_id, timestamp, original_value, corrected_value, affected_record_count)]
}
stopifnot(
  isTRUE(all.equal(engine_summaries$in_memory, engine_summaries$partitioned_hash,
                   check.attributes = FALSE)),
  isTRUE(all.equal(engine_issues$in_memory, engine_issues$partitioned_hash,
                   check.attributes = FALSE))
)

# TIME-004 proposes, but does not apply, a shift to one bin after the first
# reading of the bin (08:20:01 + 300 s).
time004 <- engine_issues$in_memory[rule_id == "TIME-004"]
stopifnot(
  identical(time004$original_value, "2026-06-01T08:24:59Z"),
  identical(time004$corrected_value, "2026-06-01T08:25:01Z")
)

cat("Test 3: the human-review gate is unchanged (in_memory pipeline)\n")
fixture <- write_fixture("gate_in_memory", "in_memory")
input_md5 <- unname(tools::md5sum(fixture$data_path))
# Without approval the draft policy stops for review; nothing is cleaned.
expect_status(run_script("audit_decide_clean.R", fixture$profile_path), 3L)
decision <- yaml::read_yaml(file.path(latest_run(fixture), "cleaning_decision.yaml"))
human_ids <- vapply(decision$human_review_items, function(x) x$rule_id, character(1))
review_ids <- vapply(decision$analysis_stage_review_items, function(x) x$rule_id, character(1))
plan_ids <- vapply(decision$plan, function(x) x$rule_id, character(1))
stopifnot(
  identical(decision$verdict, "human_review_required"),
  all(setdiff(rule_ids, "VALUE-005") %in% human_ids),
  "VALUE-005" %in% review_ids,
  !any(rule_ids %in% plan_ids),
  !length(list.files(file.path(fixture$directory, "results"), pattern = "^cgm-cleaning-")),
  identical(unname(tools::md5sum(fixture$data_path)), input_md5)
)
# With a reviewer's approval only the automatic plan is applied: the one TIME-001
# record is excluded and Low is standardized; every record flagged by the
# sequence rules stays in the cleaned layer.
expect_status(run_script(
  "audit_decide_clean.R",
  c(fixture$profile_path, "--approved-by", "deterministic-test-suite")
), 0L)
cleaning_run <- list.files(file.path(fixture$directory, "results"),
                           pattern = "^cgm-cleaning-", full.names = TRUE)
stopifnot(length(cleaning_run) == 1L)
cleaning_log <- as.data.table(read_parquet(file.path(cleaning_run, "cleaning_log.parquet")))
cleaned <- as.data.table(read_parquet(file.path(cleaning_run, "observations_cleaned.parquet")))
excluded <- cleaning_log[disposition == "excluded"]
stopifnot(
  identical(excluded$rule_id, "TIME-001"),
  all(cleaning_log[disposition != "excluded", rule_id] == "VALUE-003"),
  nrow(cleaned) == nrow(input_data) - 1L,
  identical(unname(tools::md5sum(fixture$data_path)), input_md5)
)


cat("Test 4: without a second clock the two-clock rules are skipped, not passed\n")
for (engine in c("in_memory", "partitioned_hash")) {
  fixture <- write_fixture(paste0("one_clock_", engine), engine, map_system = FALSE)
  expect_status(run_script("audit_cgm.R", fixture$profile_path), 0L)
  summary <- fread(file.path(latest_run(fixture), "quality_summary.csv"))
  stopifnot(
    all(summary[rule_id %in% c("DUP-002", "DUP-003"), result_status] == "skipped"),
    all(summary[rule_id %in% c("DUP-002", "DUP-003"), execution_coverage] == "not_executed"),
    summary[rule_id == "TIME-004", affected_records] == expected_counts[["TIME-004"]]
  )
}

cat("All sequence rule tests passed.\n")
