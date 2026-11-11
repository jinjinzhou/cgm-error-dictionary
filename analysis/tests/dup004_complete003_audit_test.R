#!/usr/bin/env Rscript

# Tests for DUP-004 and COMPLETE-003 in both audit engines
# (analysis/R/cgm_shift_and_missingness_rules.R).
#
# Covers:
#   1. COMPLETE-003 from summed per-group counts equals the reference
#      summary (summarise_complete003_gap_risk) on all transitions, so the
#      partitioned engine's bucket-by-bucket evaluation gives the same answer.
#   2. DUP-004 finds a run repeated a day later and anchors the finding at the
#      first reading of the copy.
#   3. End to end, both engines (in_memory and partitioned_hash) report the
#      same DUP-004 and COMPLETE-003 findings.
#      Entries checked outside the audit say where, not "no handler".
#   4. The human-review gate is unchanged: DUP-004 routes to human review,
#      COMPLETE-003 is carried forward as an analysis review item, and with a
#      designated reviewer's approval only the TIME-001 record is removed; no record flagged
#      by these rules is.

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
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "cgm_selective_missingness.R"))
source(file.path(analysis_root, "R", "cgm_shift_and_missingness_rules.R"))
rscript_binary <- file.path(R.home("bin"), "Rscript")
test_root <- file.path(tempdir(), paste0("dup004-complete003-test-", Sys.getpid()))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

config <- read_analysis_config(file.path(analysis_root, "config", "analysis_config.yaml"))
checklist <- yaml::read_yaml(file.path(analysis_root, "config", "cgm_quality_checklist.yaml"))
rule_by_id <- stats::setNames(checklist$rules, vapply(checklist$rules, `[[`, character(1), "id"))
rule_ids <- c("DUP-004", "COMPLETE-003")

# Six participants, three days of five-minute readings each. Readings that
# follow a value above 200 mg/dL are dropped, so gaps start more often after
# high glucose (a COMPLETE-003 signal). For P1, the hour from 08:00 on day 2
# is repeated at 08:00 on day 3 (a DUP-004 signal at a 1440-minute shift).
start <- as.POSIXct("2026-03-01 00:00:00", tz = "UTC")
build_participant <- function(id, phase) {
  minutes <- seq(0, 3 * 1440 - 5, by = 5)
  glucose <- round(140 + 80 * sin(2 * pi * (minutes / 360) + phase) +
                     10 * sin(2 * pi * minutes / 47))
  data.table(patient_id = id, timestamp = start + 60 * minutes, glucose = glucose)
}
observations <- rbindlist(lapply(seq_len(6), function(i) build_participant(sprintf("P%d", i), i)))
copy_from <- observations[patient_id == "P1" &
  timestamp >= start + 86400 + 8 * 3600 & timestamp < start + 86400 + 9 * 3600]
observations[patient_id == "P1" &
  timestamp >= start + 2 * 86400 + 8 * 3600 & timestamp < start + 2 * 86400 + 9 * 3600,
  glucose := copy_from$glucose]
setorder(observations, patient_id, timestamp)
observations[, after_high := shift(glucose) > 200 & shift(glucose, 2) <= 200, by = patient_id]
observations <- observations[!(after_high %in% TRUE)][, after_high := NULL]
observations[, source_record_index := .I]

as_analysis_records <- function(x) {
  x[, .(patient_id, t = as.numeric(timestamp), glucose,
        source_order = source_record_index, source_record_index)]
}

cat("Test 1: COMPLETE-003 from summed counts equals the reference summary\n")
records <- as_analysis_records(observations)
halves <- split(records, records$patient_id %in% c("P1", "P2", "P3"))
summed <- complete003_findings_from_counts(
  rbindlist(lapply(halves, function(h) complete003_stratum_counts(h, config)$counts)),
  config
)$strata
transitions <- build_complete003_gap_transitions(
  as.data.frame(observations[, .(patient_id, timestamp, glucose_mg_dl = glucose)]),
  config
)$transitions
reference <- rbindlist(lapply(COMPLETE003_AUDIT_VARIABLES, function(variable) {
  as.data.table(summarise_complete003_gap_risk(
    transitions, variable, config$analysis$complete003_selective_missingness
  ))
}))
compare <- merge(
  summed[, .(variable, level, eligible_transitions, gap_onsets, gap_onset_risk_pct,
             patient_equal_weight_risk_pct, diagnostic_signal)],
  reference[, .(variable, level, ref_n = eligible_transitions, ref_gaps = gap_onsets,
                ref_risk = gap_onset_risk_pct, ref_equal = patient_equal_weight_risk_pct,
                ref_signal = diagnostic_signal)],
  by = c("variable", "level")
)
stopifnot(
  nrow(compare) == nrow(reference),
  all(compare$eligible_transitions == compare$ref_n),
  all(compare$gap_onsets == compare$ref_gaps),
  isTRUE(all.equal(compare$gap_onset_risk_pct, compare$ref_risk)),
  isTRUE(all.equal(compare$patient_equal_weight_risk_pct, compare$ref_equal)),
  identical(compare$diagnostic_signal, compare$ref_signal),
  any(compare[variable == "preceding_glucose_range", diagnostic_signal])
)

cat("Test 2: DUP-004 finds the repeated hour and points at the copy\n")
dup004 <- detect_dup004_audit(records, rule_by_id, "source_record_index")
copy_start <- start + 2 * 86400 + 8 * 3600
stopifnot(
  nrow(dup004$findings) >= 1L,
  all(dup004$findings$patient_id == "P1"),
  any(dup004$findings$timestamp == copy_start),
  dup004$not_assessed == 0L,
  grepl("^shift 1440 min", dup004$findings[timestamp == copy_start, original_value][[1]])
)
copy_record <- dup004$findings[timestamp == copy_start, source_record_index][[1]]
stopifnot(observations[source_record_index == copy_record, timestamp] == copy_start)

cat("Test 2b: overlapping DUP-004 findings count each record once\n")
# The same hour appears on days 0, 1 and 2: two one-day pairs share the day-1
# block, which must be counted once (36 records, not 48).
# The block is a regular, varying run built here, so dropped readings do not
# break it.
in_hour <- function(x, day) x$timestamp >= start + day * 86400 + 14 * 3600 &
  x$timestamp < start + day * 86400 + 15 * 3600
triple <- copy(observations[patient_id == "P2"])
triple <- triple[!(in_hour(triple, 0) | in_hour(triple, 1) | in_hour(triple, 2))]
block <- data.table(patient_id = "P2",
                    timestamp = start + 14 * 3600 + 300 * (0:11),
                    glucose = c(101, 105, 112, 118, 121, 119, 114, 108, 103, 99, 97, 98))
for (day in 0:2) triple <- rbind(triple, copy(block)[, timestamp := timestamp + day * 86400],
                                 fill = TRUE)
setorder(triple, timestamp)
triple[, source_record_index := .I]
triple_found <- detect_dup004_audit(as_analysis_records(triple), rule_by_id, "source_record_index")
stopifnot(
  nrow(triple_found$findings) == 2L,
  sum(triple_found$findings$group_records) == 36
)

cat("Test 2c: COMPLETE-003 with no assessable participant is skipped, not passed\n")
crowded <- data.table(
  patient_id = rep(c("Q1", "Q2"), each = 200),
  t = rep(as.numeric(start) + 60 * (0:199), 2),
  glucose = rep(100 + (0:199) %% 40, 2),
  source_order = 1:400, source_record_index = 1:400
)
crowded_counts <- complete003_stratum_counts(crowded, config)
stopifnot(
  crowded_counts$assessed == 0L,
  crowded_counts$not_assessed == 2L,
  identical(complete003_result_status(FALSE, crowded_counts$assessed), "skipped"),
  identical(cgm_shift_missingness_coverage("COMPLETE-003", 2L, crowded_counts$assessed), "not_executed")
)

cat("Test 3: both engines report the same findings end to end\n")
input_data <- observations[, .(
  person_key = patient_id,
  display_time = format(timestamp, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  glucose_value = as.character(glucose)
)]
# One record with an unreadable time (TIME-001) gives the approved plan
# something to apply, so the gate test below reaches the cleaning step.
input_data <- rbind(input_data, data.table(
  person_key = "P6", display_time = "not-a-time", glucose_value = "120"
))
write_fixture <- function(name, engine) {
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
  profile <- list(
    project = name,
    input = list(path = "observations.parquet", format = "parquet"),
    columns = list(patient_id = "person_key", timestamp = "display_time",
                   glucose = "glucose_value"),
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
  stopifnot(
    identical(summary[rule_id == "DUP-004", result_status], "warning"),
    identical(summary[rule_id == "DUP-004", execution_coverage], "full"),
    identical(summary[rule_id == "COMPLETE-003", result_status], "warning"),
    identical(summary[rule_id == "COMPLETE-003", execution_coverage], "partial"),
    summary[rule_id == "DUP-004", finding_count] == nrow(dup004$findings),
    all(startsWith(summary[rule_id %in% names(CGM_RULES_CHECKED_OUTSIDE_AUDIT), status_reason],
                   "Checked outside the audit")),
    all(summary[rule_id %in% names(CGM_RULES_CHECKED_OUTSIDE_AUDIT), execution_coverage] == "not_executed"),
    !any(issues$action_applied)
  )
  engine_summaries[[engine]] <- summary[rule_id %in% rule_ids,
    .(rule_id, result_status, execution_coverage, finding_count, affected_records)]
  engine_issues[[engine]] <- issues[rule_id %in% rule_ids][order(rule_id, original_value),
    .(rule_id, patient_id, timestamp, original_value, affected_record_count)]
}
stopifnot(
  isTRUE(all.equal(engine_summaries$in_memory, engine_summaries$partitioned_hash,
                   check.attributes = FALSE)),
  isTRUE(all.equal(engine_issues$in_memory, engine_issues$partitioned_hash,
                   check.attributes = FALSE)),
  any(grepl("^preceding_glucose_range = ", engine_issues$in_memory[rule_id == "COMPLETE-003", original_value]))
)

cat("Test 4: the human-review gate is unchanged (in_memory pipeline)\n")
fixture <- write_fixture("gate_in_memory", "in_memory")
input_md5 <- unname(tools::md5sum(fixture$data_path))
expect_status(run_script("audit_decide_clean.R", fixture$profile_path), 3L)
decision <- yaml::read_yaml(file.path(latest_run(fixture), "cleaning_decision.yaml"))
human_ids <- vapply(decision$human_review_items, function(x) x$rule_id, character(1))
review_ids <- vapply(decision$analysis_stage_review_items, function(x) x$rule_id, character(1))
plan_ids <- vapply(decision$plan, function(x) x$rule_id, character(1))
stopifnot(
  identical(decision$verdict, "human_review_required"),
  "DUP-004" %in% human_ids,
  "COMPLETE-003" %in% review_ids,
  !any(rule_ids %in% plan_ids),
  !length(list.files(file.path(fixture$directory, "results"), pattern = "^cgm-cleaning-")),
  identical(unname(tools::md5sum(fixture$data_path)), input_md5)
)
expect_status(run_script(
  "audit_decide_clean.R",
  c(fixture$profile_path, "--approved-by", "deterministic-test-suite")
), 0L)
cleaning_run <- list.files(file.path(fixture$directory, "results"),
                           pattern = "^cgm-cleaning-", full.names = TRUE)
stopifnot(length(cleaning_run) == 1L)
cleaned <- as.data.table(read_parquet(file.path(cleaning_run, "observations_cleaned.parquet")))
cleaning_log <- as.data.table(read_parquet(file.path(cleaning_run, "cleaning_log.parquet")))
stopifnot(
  identical(cleaning_log[disposition == "excluded", rule_id], "TIME-001"),
  nrow(cleaned) == nrow(input_data) - 1L,
  identical(unname(tools::md5sum(fixture$data_path)), input_md5)
)

cat("All DUP-004 and COMPLETE-003 audit tests passed.\n")
