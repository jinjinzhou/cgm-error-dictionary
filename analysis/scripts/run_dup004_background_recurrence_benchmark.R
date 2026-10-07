#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(yaml))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "dup004_benchmark.R"))

arguments <- commandArgs(trailingOnly = TRUE)
result_root <- if (length(arguments)) {
  normalizePath(arguments[[1]], mustWork = FALSE)
} else file.path(analysis_root, "results", "dup004_background_recurrence")
run_id <- paste0(
  "dup004-background-recurrence-",
  format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
)
output_directory <- file.path(result_root, run_id)
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

seed <- 20260802L
participant_count <- 50L
days <- 7L
candidate_shifts <- c(60, 300, 1440)
scenario_definitions <- data.frame(
  scenario = c(
    "iid_integer",
    "autocorrelated",
    "stable_low_innovation",
    "piecewise_flat",
    "exact_daily_periodic"
  ),
  family_role = c(
    "reference_negative",
    "reference_negative",
    "challenge_negative",
    "ambiguity_stress",
    "ambiguity_stress"
  ),
  interpretation = c(
    "Independent integer values; no duplicated sequence injected.",
    "Smooth CGM-like integer trajectory; no duplicated sequence injected.",
    "Low-innovation rounded trajectory; recurrence stress without a known duplication mechanism.",
    "A deliberately flat 24-reading segment tests overlap with frozen-signal signatures.",
    "A deliberately repeated daily template tests periodic recurrence without duplicated ingestion."
  ),
  stringsAsFactors = FALSE
)
utils::write.csv(
  scenario_definitions,
  file.path(output_directory, "scenario_definitions.csv"),
  row.names = FALSE
)

scenario_summaries <- list()
shift_summaries <- list()
candidate_findings <- list()
input_immutable <- TRUE
elapsed_background <- system.time({
  for (scenario_index in seq_len(nrow(scenario_definitions))) {
    scenario <- scenario_definitions$scenario[[scenario_index]]
    family <- dup004_generate_family(
      scenario,
      participant_count = participant_count,
      days = days,
      seed = seed + scenario_index * 100000L
    )
    before <- serialize(family, NULL)
    findings <- detect_fixed_shift_sequences(
      family,
      patient_col = "patient_id",
      timestamp_col = "timestamp",
      glucose_col = "glucose_mg_dl",
      candidate_shift_minutes = candidate_shifts
    )
    input_immutable <- input_immutable && identical(serialize(family, NULL), before)
    summary <- dup004_summarise_scenario(
      scenario,
      scenario_definitions$family_role[[scenario_index]],
      family,
      findings,
      candidate_shift_minutes = candidate_shifts
    )
    scenario_summaries[[scenario_index]] <- summary$scenario
    shift_summaries[[scenario_index]] <- summary$shifts
    if (nrow(findings)) {
      findings$scenario <- scenario
      findings$family_role <- scenario_definitions$family_role[[scenario_index]]
      candidate_findings[[length(candidate_findings) + 1L]] <- findings
    }
  }
})
scenario_summary <- do.call(rbind, scenario_summaries)
shift_summary <- do.call(rbind, shift_summaries)
all_findings <- if (length(candidate_findings)) {
  do.call(rbind, candidate_findings)
} else empty_fixed_shift_sequences()

injection_base <- dup004_generate_family(
  "autocorrelated",
  participant_count = 45L,
  days = days,
  seed = seed + 900000L
)
injection_base$scenario <- "injected_autocorrelated"
injected <- dup004_inject_exact_sequences(
  injection_base,
  candidate_shift_minutes = candidate_shifts,
  sequence_length = 12L
)
injected_before <- serialize(injected$data, NULL)
elapsed_injection <- system.time({
  injected_findings <- detect_fixed_shift_sequences(
    injected$data,
    patient_col = "patient_id",
    timestamp_col = "timestamp",
    glucose_col = "glucose_mg_dl",
    candidate_shift_minutes = candidate_shifts
  )
})
input_immutable <- input_immutable &&
  identical(serialize(injected$data, NULL), injected_before)
injection_recovery <- dup004_score_injections(
  injected_findings,
  injected$truth
)
injection_summary <- do.call(rbind, lapply(candidate_shifts, function(shift_minutes) {
  subset <- injection_recovery[injection_recovery$shift_minutes == shift_minutes, , drop = FALSE]
  data.frame(
    shift_minutes = shift_minutes,
    injected_sequences = nrow(subset),
    recovered_sequences = sum(subset$recovered),
    signature_recall = mean(subset$recovered),
    stringsAsFactors = FALSE
  )
}))

overlap_guard_passed <- inherits(tryCatch(
  detect_fixed_shift_sequences(
    injection_base,
    "patient_id",
    "timestamp",
    "glucose_mg_dl",
    candidate_shift_minutes = 5
  ),
  error = identity
), "error")

reference_negative_zero_recurrence <- all(
  scenario_summary$participants_with_candidate[
    scenario_summary$family_role == "reference_negative"
  ] == 0L
)
# A run must hold at least minimum_distinct_values (3) distinct values, so
# flat stretches are left to SIGNAL-002 and are not reported here.
plateau_stress_not_reported <- scenario_summary$participants_with_candidate[
  scenario_summary$scenario == "piecewise_flat"
] == 0L
periodic_stress_detected <- shift_summary$participants_with_candidate[
  shift_summary$scenario == "exact_daily_periodic" &
    shift_summary$shift_minutes == 1440
] == participant_count
all_injections_recovered <- all(injection_recovery$recovered)
invariants <- list(
  input_immutable = input_immutable,
  overlap_guard_rejects_five_minute_shift = overlap_guard_passed,
  reference_negative_zero_recurrence_observed = reference_negative_zero_recurrence,
  designed_plateau_stress_not_reported = plateau_stress_not_reported,
  designed_periodic_stress_detected_at_1440_minutes = periodic_stress_detected,
  all_injected_exact_sequences_recovered = all_injections_recovered,
  all_reported_windows_nonoverlapping =
    all(!all_findings$windows_overlap) &&
    all(!injected_findings$windows_overlap)
)
status <- if (all(unlist(invariants))) "passed" else "failed"

utils::write.csv(
  scenario_summary,
  file.path(output_directory, "scenario_summary.csv"),
  row.names = FALSE
)
utils::write.csv(
  shift_summary,
  file.path(output_directory, "shift_summary.csv"),
  row.names = FALSE
)
utils::write.csv(
  all_findings,
  file.path(output_directory, "candidate_findings.csv"),
  row.names = FALSE
)
utils::write.csv(
  injection_recovery,
  file.path(output_directory, "injection_recovery.csv"),
  row.names = FALSE
)
utils::write.csv(
  injection_summary,
  file.path(output_directory, "injection_summary.csv"),
  row.names = FALSE
)

validation_summary <- list(
  run_id = run_id,
  created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  status = status,
  estimand = paste(
    "Recurrence of the exact, regular-cadence, nonoverlapping DUP-004",
    "signature in deterministic synthetic families and recovery of explicitly",
    "injected exact sequences."
  ),
  claim_boundary = paste(
    "The benchmark estimates signature recurrence and injected-signature",
    "recovery only. It does not estimate mechanism-level precision, real-cohort",
    "prevalence, physiological validity, or a justified cleaning action."
  ),
  seed = seed,
  candidate_shift_minutes = as.list(candidate_shifts),
  search_any_shift = TRUE,
  any_shift_minimum_sequence_length = 36L,
  censored_values_mg_dl = list(39, 401),
  minimum_distinct_values = 3L,
  maximum_window_repeats = 20L,
  minimum_sequence_length = 12L,
  minimum_value_agreement = 0.95,
  expected_interval_minutes = 5,
  interval_tolerance_seconds = 1,
  background_participants_per_family = participant_count,
  background_days_per_participant = days,
  injected_participants = nrow(injection_recovery),
  elapsed_background_seconds = unname(elapsed_background[["elapsed"]]),
  elapsed_injection_seconds = unname(elapsed_injection[["elapsed"]]),
  invariants = invariants
)
write_yaml(validation_summary, file.path(output_directory, "validation_summary.yaml"))

output_files <- c(
  "scenario_definitions.csv",
  "scenario_summary.csv",
  "shift_summary.csv",
  "candidate_findings.csv",
  "injection_recovery.csv",
  "injection_summary.csv",
  "validation_summary.yaml"
)
run_manifest <- list(
  run_id = run_id,
  created_utc = validation_summary$created_utc,
  status = status,
  synthetic_data_only = TRUE,
  source_handler = file.path(analysis_root, "R", "cgm_quality_handlers.R"),
  source_handler_md5 = unname(tools::md5sum(file.path(
    analysis_root, "R", "cgm_quality_handlers.R"
  ))),
  benchmark_helpers = file.path(analysis_root, "R", "dup004_benchmark.R"),
  benchmark_helpers_md5 = unname(tools::md5sum(file.path(
    analysis_root, "R", "dup004_benchmark.R"
  ))),
  benchmark_script = normalizePath(script_path),
  benchmark_script_md5 = unname(tools::md5sum(normalizePath(script_path))),
  outputs = as.list(output_files),
  output_md5 = as.list(unname(tools::md5sum(file.path(output_directory, output_files)))),
  r_version = R.version.string,
  package_versions = list(yaml = as.character(utils::packageVersion("yaml")))
)
write_yaml(run_manifest, file.path(output_directory, "run_manifest.yaml"))
write_yaml(list(
  run_id = run_id,
  output_directory = normalizePath(output_directory),
  validation_summary = normalizePath(file.path(output_directory, "validation_summary.yaml")),
  run_manifest = normalizePath(file.path(output_directory, "run_manifest.yaml"))
), file.path(result_root, "latest_run.yaml"))

if (!identical(status, "passed")) {
  stop("DUP-004 background-recurrence benchmark invariants failed.", call. = FALSE)
}
cat(normalizePath(output_directory), "\n")
