#!/usr/bin/env Rscript

# Deterministic tests for the governed cleaning decision and apply layer.
#
# Covers:
#   1. Full automatic path: signed policy + findings inside the envelope ->
#      auto_clean_approved -> cleaning without human input -> verification
#      re-audit resolves every planned rule; raw input untouched.
#   2. Burden gate: dense synthetic errors -> human_review_required; cleaning
#      refuses without --approved-by and completes with it.
#   3. Unsigned policy gate: draft policy downgrades an automatic verdict.
#   4. Stop-class blocker: a failed PROV rule -> blocked; cleaning refuses
#      even with a reviewer's approval.
#   5. Tamper guard: an audit artifact edited after the decision -> refusal.
#   6. Fingerprint guard: input data changed after the audit -> refusal.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
rscript_binary <- file.path(R.home("bin"), "Rscript")
test_root <- file.path(tempdir(), paste0("cleaning-layer-test-", Sys.getpid()))
dir.create(test_root, recursive = TRUE, showWarnings = FALSE)

run_script <- function(script, arguments) {
  suppressWarnings(system2(
    rscript_binary,
    shQuote(c(file.path(analysis_root, "scripts", script), arguments)),
    stdout = TRUE, stderr = TRUE
  ))
}
status_of <- function(output) attr(output, "status") %||% 0L
`%||%` <- function(x, y) if (is.null(x)) y else x

write_policy_fixture <- function(path, approval_status) {
  policy <- yaml::read_yaml(
    file.path(analysis_root, "config", "cleaning_decision_policy.yaml")
  )
  if (identical(approval_status, "approved")) {
    policy$policy$approval$status <- "approved"
    policy$policy$approval$approved_by <- "deterministic-test-suite"
    policy$policy$approval$approved_utc <- "2026-08-14T00:00:00Z"
  } else {
    # Force a draft regardless of the repository policy's current state.
    policy$policy$approval$status <- "draft"
    policy$policy$approval$approved_by <- ""
    policy$policy$approval$approved_utc <- ""
  }
  yaml::write_yaml(policy, path)
  path
}
signed_policy_path <- write_policy_fixture(
  file.path(test_root, "signed_policy.yaml"), "approved"
)
draft_policy_path <- write_policy_fixture(
  file.path(test_root, "draft_policy.yaml"), "draft"
)

make_dataset <- function(directory, dense_errors = FALSE) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  set.seed(20260814)
  participants <- sprintf("TST%03d", 1:3)
  slots <- seq(
    as.POSIXct("2026-02-01 00:00:00", tz = "UTC"),
    by = "5 min",
    length.out = if (dense_errors) 40 else 200
  )
  slot_text <- format(slots, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  base <- rbindlist(lapply(seq_along(participants), function(index) {
    data.table(
      person_key = participants[[index]],
      reading_time_utc = slot_text,
      # Noise keeps the trace from repeating exactly: a pure sine repeats
      # with a fixed shift, which DUP-004 rightly flags for review.
      glucose_value = as.character(round(
        130 + index * 4 + 30 * sin(seq_along(slots) / 7) +
          stats::rnorm(length(slots), 0, 3)
      )),
      glucose_original = NA_character_,
      glucose_censor = "none"
    )
  }))
  base[, glucose_original := glucose_value]

  poke <- function(participant, slot, column, value) {
    base[
      person_key == participant & reading_time_utc == slot_text[[slot]],
      (column) := value
    ]
  }
  # Structural definite findings (inside the automatic envelope).
  poke("TST001", 3, "person_key", "")
  poke("TST001", 5, "reading_time_utc", NA_character_)
  poke("TST002", 5, "reading_time_utc", NA_character_)
  poke("TST003", 5, "reading_time_utc", NA_character_)
  poke("TST001", 8, "glucose_value", "device_error")
  poke("TST001", 8, "glucose_original", "device_error")
  poke("TST002", 8, "glucose_value", "----")
  poke("TST002", 8, "glucose_original", "----")
  poke("TST003", 10, "glucose_value", "10")
  poke("TST003", 10, "glucose_original", "10")
  poke("TST003", 11, "glucose_value", "600")
  poke("TST003", 11, "glucose_original", "600")
  base[
    person_key == "TST001" & reading_time_utc == slot_text[[13]],
    `:=`(glucose_value = "Low", glucose_original = "Low", glucose_censor = "low")
  ]
  base[
    person_key == "TST002" & reading_time_utc == slot_text[[13]],
    `:=`(glucose_value = "High", glucose_original = "High", glucose_censor = "high")
  ]
  duplicates <- copy(base[
    person_key %in% c("TST001", "TST002") & reading_time_utc == slot_text[[16]]
  ])
  conflict <- copy(base[
    person_key == "TST003" & reading_time_utc == slot_text[[18]]
  ])
  conflict[, `:=`(
    glucose_value = "260", glucose_original = "260", glucose_censor = "none"
  )]
  extra <- if (dense_errors) {
    # Push the exclusion share above the 5% policy cap.
    more_conflicts <- rbindlist(lapply(20:24, function(slot) {
      altered <- copy(base[
        person_key == "TST003" & reading_time_utc == slot_text[[slot]]
      ])
      altered[, `:=`(
        glucose_value = "310", glucose_original = "310", glucose_censor = "none"
      )]
      altered
    }))
    more_conflicts
  } else {
    NULL
  }
  synthetic <- rbindlist(
    Filter(Negate(is.null), list(base, duplicates, conflict, extra)),
    use.names = TRUE
  )
  setorder(synthetic, person_key, reading_time_utc, glucose_value, na.last = TRUE)
  data_path <- file.path(directory, "observations.parquet")
  write_parquet(synthetic, data_path, compression = "zstd")
  profile <- list(
    project = basename(directory),
    input = list(path = "observations.parquet", format = "parquet"),
    columns = list(
      patient_id = "person_key",
      timestamp = "reading_time_utc",
      glucose = "glucose_value",
      glucose_original = "glucose_original",
      glucose_censor = "glucose_censor"
    ),
    time = list(timezone = "UTC", timestamp_semantics = "offset_aware_instant"),
    device = list(profile_id = "dexcom_g6_aireadi_v3"),
    glucose_unit = "mg/dL",
    profile = "conservative_cgm_v1",
    mode = "audit_only",
    output_directory = "results",
    execution = list(
      engine = "in_memory",
      max_rows_in_memory = 1000000,
      protected_output_confirmed = TRUE
    )
  )
  profile_path <- file.path(directory, "dataset_profile.yaml")
  yaml::write_yaml(profile, profile_path)
  list(
    directory = directory,
    data_path = data_path,
    profile_path = profile_path,
    rows = nrow(synthetic)
  )
}

latest_run_directory <- function(fixture) {
  pointer <- yaml::read_yaml(
    file.path(fixture$directory, "results", "latest_run.yaml")
  )
  pointer$output_directory
}

cat("Test 1: automatic end-to-end path inside the signed envelope\n")
quiet <- make_dataset(file.path(test_root, "quiet"), dense_errors = FALSE)
input_md5_before <- unname(tools::md5sum(quiet$data_path))
pipeline_output <- run_script(
  "audit_decide_clean.R",
  c(quiet$profile_path, "--policy", signed_policy_path)
)
stopifnot(identical(status_of(pipeline_output), 0L))
quiet_run <- latest_run_directory(quiet)
decision <- yaml::read_yaml(file.path(quiet_run, "cleaning_decision.yaml"))
stopifnot(identical(decision$verdict, "auto_clean_approved"))
pipeline_summary <- yaml::read_yaml(file.path(quiet_run, "pipeline_summary.yaml"))
stopifnot(identical(pipeline_summary$outcome, "cleaned_and_verified"))
cleaning_run <- pipeline_summary$cleaning_run_directory
manifest <- yaml::read_yaml(file.path(cleaning_run, "cleaning_manifest.yaml"))
stopifnot(
  identical(manifest$approval$mode, "automatic_within_approved_policy"),
  manifest$reconciliation$rows_in ==
    manifest$reconciliation$rows_retained + manifest$reconciliation$rows_excluded,
  manifest$reconciliation$rows_excluded == 12L,
  manifest$reconciliation$rows_standardized == 2L,
  isFALSE(manifest$raw_input_modified)
)
cleaned <- setDT(read_parquet(file.path(cleaning_run, "observations_cleaned.parquet")))
cleaning_log <- setDT(read_parquet(file.path(cleaning_run, "cleaning_log.parquet")))
stopifnot(
  nrow(cleaned) == quiet$rows - 12L,
  nrow(cleaning_log) == 14L,
  all(!is.na(cleaned$timestamp)),
  all(nzchar(cleaned$patient_id)),
  all(is.finite(cleaned$glucose_mg_dl)),
  cleaned[, .N, by = .(patient_id, timestamp, glucose_mg_dl)][N > 1L, .N] == 0L,
  all(c(
    "rule_id", "checklist_version", "patient_id", "source_file",
    "source_record_id", "original_timestamp", "original_glucose",
    "standardized_timestamp", "standardized_glucose", "error_category",
    "certainty", "action", "action_reason", "processing_run_id",
    "software_version"
  ) %in% names(cleaning_log)),
  all(cleaning_log$action_applied),
  identical(unname(tools::md5sum(quiet$data_path)), input_md5_before)
)
verification_summary <- fread(file.path(
  pipeline_summary$verification_run_directory, "quality_summary.csv"
))
planned_rules <- vapply(decision$plan, function(x) x$rule_id, character(1))
exclusion_rules <- intersect(
  c("TIME-001", "ID-001", "VALUE-002", "VALUE-004", "VALUE-001", "DUP-001"),
  planned_rules
)
stopifnot(all(
  verification_summary[rule_id %in% exclusion_rules, result_status] == "passed"
))
cat("  passed\n")

cat("Test 2: burden gate requires and records a designated reviewer's approval (not a blank name)\n")
dense <- make_dataset(file.path(test_root, "dense"), dense_errors = TRUE)
dense_pipeline <- run_script(
  "audit_decide_clean.R",
  c(dense$profile_path, "--policy", signed_policy_path)
)
stopifnot(identical(status_of(dense_pipeline), 3L))
dense_run <- latest_run_directory(dense)
dense_decision <- yaml::read_yaml(file.path(dense_run, "cleaning_decision.yaml"))
stopifnot(identical(dense_decision$verdict, "human_review_required"))
burden_reasons <- vapply(
  dense_decision$human_review_items, `[[`, character(1), "rule_id"
)
stopifnot("BURDEN" %in% burden_reasons)
# The review packet names no participant. A strict participant limit, on a
# copy of the audit run, makes the per-participant burden item appear; its
# estimates must be only in cleaning_decision_participant_burden.csv.
strict_policy <- yaml::read_yaml(signed_policy_path)
strict_policy$burden_limits$max_participant_excluded_record_pct <- 1
strict_policy_path <- file.path(test_root, "strict_participant_policy.yaml")
yaml::write_yaml(strict_policy, strict_policy_path)
strict_run <- file.path(test_root, "strict_run")
dir.create(strict_run)
invisible(file.copy(list.files(dense_run, full.names = TRUE), strict_run, recursive = TRUE))
invisible(run_script("decide_cleaning_action.R", c(strict_run, strict_policy_path)))
strict_decision <- yaml::read_yaml(file.path(strict_run, "cleaning_decision.yaml"))
participant_item <- Filter(
  function(item) identical(item$rule_id, "BURDEN") &&
    grepl("participant", item$reason),
  strict_decision$human_review_items
)
stopifnot(length(participant_item) == 1L)
packet_text <- c(
  readLines(file.path(strict_run, "cleaning_decision.md")),
  readLines(file.path(strict_run, "cleaning_decision.yaml"))
)
stopifnot(!any(grepl("TST00[0-9]", packet_text)))
stopifnot(any(grepl("cleaning_decision_participant_burden.csv", packet_text, fixed = TRUE)))
burden_csv <- fread(file.path(strict_run, "cleaning_decision_participant_burden.csv"))
stopifnot(any(grepl("^TST00[0-9]$", burden_csv$patient_id)))
refused <- run_script(
  "run_cgm_cleaning.R",
  c(dense$profile_path, dense_run, "--policy", signed_policy_path)
)
stopifnot(!identical(status_of(refused), 0L))
# A name made only of spaces is refused by both commands, and nothing is cleaned.
blank_clean <- run_script(
  "run_cgm_cleaning.R",
  c(dense$profile_path, dense_run, "--policy", signed_policy_path, "--approved-by", "   ")
)
stopifnot(!identical(status_of(blank_clean), 0L))
stopifnot(any(grepl("needs a person's name", blank_clean)))
blank_pipeline <- run_script(
  "audit_decide_clean.R",
  c(dense$profile_path, "--policy", signed_policy_path, "--approved-by", " ")
)
stopifnot(!identical(status_of(blank_pipeline), 0L))
stopifnot(any(grepl("needs a person's name", blank_pipeline)))
stopifnot(!file.exists(file.path(dense$directory, "results", "latest_cleaning_run.yaml")))
approved <- run_script(
  "run_cgm_cleaning.R",
  c(dense$profile_path, dense_run, "--policy", signed_policy_path,
    "--approved-by", "Test Reviewer",
    "--approval-note", "Deterministic test approval")
)
stopifnot(identical(status_of(approved), 0L))
dense_cleaning_pointer <- yaml::read_yaml(
  file.path(dense$directory, "results", "latest_cleaning_run.yaml")
)
dense_manifest <- yaml::read_yaml(
  file.path(dense_cleaning_pointer$output_directory, "cleaning_manifest.yaml")
)
stopifnot(
  identical(dense_manifest$approval$mode, "named_human_approval"),
  identical(dense_manifest$approval$approved_by, "Test Reviewer")
)
cat("  passed\n")

cat("Test 3: an unsigned (draft) policy downgrades the automatic verdict\n")
draft_decide <- run_script(
  "decide_cleaning_action.R",
  c(quiet_run, draft_policy_path)
)
stopifnot(identical(status_of(draft_decide), 3L))
draft_decision <- yaml::read_yaml(file.path(quiet_run, "cleaning_decision.yaml"))
stopifnot(
  identical(draft_decision$verdict, "human_review_required"),
  "POLICY" %in% vapply(
    draft_decision$human_review_items, `[[`, character(1), "rule_id"
  )
)
cat("  passed\n")

cat("Test 4: a failed stop-class rule blocks even a reviewer's approval\n")
blocked_run <- file.path(test_root, "blocked-audit")
stopifnot(dir.create(blocked_run, recursive = TRUE))
stopifnot(all(file.copy(
  list.files(quiet_run, full.names = TRUE), blocked_run, recursive = TRUE
)))
blocked_summary <- fread(file.path(blocked_run, "quality_summary.csv"))
blocked_summary[rule_id == "PROV-003", `:=`(
  result_status = "failed",
  status_reason = "Deterministic test: provenance failure injected."
)]
fwrite(blocked_summary, file.path(blocked_run, "quality_summary.csv"))
blocked_decide <- run_script(
  "decide_cleaning_action.R", c(blocked_run, signed_policy_path)
)
stopifnot(identical(status_of(blocked_decide), 4L))
blocked_decision <- yaml::read_yaml(file.path(blocked_run, "cleaning_decision.yaml"))
stopifnot(identical(blocked_decision$verdict, "blocked"))
blocked_clean <- run_script(
  "run_cgm_cleaning.R",
  c(quiet$profile_path, blocked_run, "--policy", signed_policy_path,
    "--approved-by", "Should Not Matter")
)
stopifnot(!identical(status_of(blocked_clean), 0L))
cat("  passed\n")

cat("Test 5: tampering with audit artifacts after the decision is refused\n")
tamper_run <- file.path(test_root, "tampered-audit")
stopifnot(dir.create(tamper_run, recursive = TRUE))
stopifnot(all(file.copy(
  list.files(quiet_run, full.names = TRUE), tamper_run, recursive = TRUE
)))
tamper_decide <- run_script(
  "decide_cleaning_action.R", c(tamper_run, signed_policy_path)
)
stopifnot(identical(status_of(tamper_decide), 0L))
tampered <- fread(file.path(tamper_run, "quality_summary.csv"))
tampered[rule_id == "DUP-001", finding_count := finding_count + 1L]
fwrite(tampered, file.path(tamper_run, "quality_summary.csv"))
tamper_clean <- run_script(
  "run_cgm_cleaning.R",
  c(quiet$profile_path, tamper_run, "--policy", signed_policy_path)
)
stopifnot(!identical(status_of(tamper_clean), 0L))
stopifnot(any(grepl("changed after the decision", tamper_clean)))
cat("  passed\n")

cat("Test 6: input files changed after the audit are refused\n")
moving <- make_dataset(file.path(test_root, "moving"), dense_errors = FALSE)
moving_audit <- run_script("audit_cgm.R", moving$profile_path)
stopifnot(identical(status_of(moving_audit), 0L))
moving_run <- latest_run_directory(moving)
moving_decide <- run_script(
  "decide_cleaning_action.R", c(moving_run, signed_policy_path)
)
stopifnot(identical(status_of(moving_decide), 0L))
drifted <- setDT(read_parquet(moving$data_path, mmap = FALSE))
drifted <- rbind(drifted, drifted[1])
write_parquet(drifted, moving$data_path, compression = "zstd")
moving_clean <- run_script(
  "run_cgm_cleaning.R",
  c(moving$profile_path, moving_run, "--policy", signed_policy_path)
)
stopifnot(!identical(status_of(moving_clean), 0L))
stopifnot(any(grepl("do not match the audited fingerprints", moving_clean)))
cat("  passed\n")

unlink(test_root, recursive = TRUE)
cat("\nAll cleaning decision and apply tests passed.\n")
