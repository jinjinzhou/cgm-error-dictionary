#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "dup004_benchmark.R"))

plateau <- dup004_generate_family(
  "piecewise_flat",
  participant_count = 3L,
  days = 2L,
  seed = 20260802L
)
plateau_before <- serialize(plateau, NULL)
plateau_findings <- detect_fixed_shift_sequences(
  plateau,
  "patient_id",
  "timestamp",
  "glucose_mg_dl",
  candidate_shift_minutes = 60,
  minimum_distinct_values = 1L
)
stopifnot(
  identical(serialize(plateau, NULL), plateau_before),
  length(unique(plateau_findings$patient_id)) == 3L,
  all(plateau_findings$reference_end < plateau_findings$candidate_start),
  all(!plateau_findings$windows_overlap)
)
# With the governed default, a run must hold at least three distinct values,
# so flat stretches (SIGNAL-002) are not reported as repeated sequences.
stopifnot(nrow(detect_fixed_shift_sequences(
  plateau, "patient_id", "timestamp", "glucose_mg_dl"
)) == 0L)

periodic <- dup004_generate_family(
  "exact_daily_periodic",
  participant_count = 3L,
  days = 2L,
  seed = 20260802L
)
periodic_findings <- detect_fixed_shift_sequences(
  periodic,
  "patient_id",
  "timestamp",
  "glucose_mg_dl",
  candidate_shift_minutes = 1440
)
stopifnot(
  length(unique(periodic_findings$patient_id)) == 3L,
  all(periodic_findings$aligned_pair_count == 288L),
  all(periodic_findings$maximal_aligned_pair_count == 288L)
)

injection_base <- dup004_generate_family(
  "autocorrelated",
  participant_count = 6L,
  days = 2L,
  seed = 20260802L
)
injected <- dup004_inject_exact_sequences(injection_base)
injection_findings <- detect_fixed_shift_sequences(
  injected$data,
  "patient_id",
  "timestamp",
  "glucose_mg_dl"
)
scored <- dup004_score_injections(injection_findings, injected$truth)
stopifnot(
  nrow(scored) == 6L,
  all(scored$preexisting_mismatches > 0L),
  all(scored$recovered),
  all(scored$matching_findings >= 1L)
)

cat("DUP-004 background-recurrence tests passed\n")
