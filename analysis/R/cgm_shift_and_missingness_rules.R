# DUP-004 and COMPLETE-003 in the audit runners:
#   DUP-004       a run of readings repeated with a fixed time shift
#   COMPLETE-003  gaps that start more often after some glucose ranges or
#                 times of day than after others (selective missingness)
#
# Both rules run on the records left after the sequence rules have set aside
# exact copies, same-time conflicts, two-clock conflicts and out-of-range
# values (detect_cgm_sequence_rules()$analysis_records), so each participant
# has at most one reading per timestamp. The detection logic is the tested
# reference code: detect_fixed_shift_sequences() in cgm_quality_handlers.R
# and build_complete003_gap_transitions() in cgm_selective_missingness.R.
#
# Detection only. Nothing here changes, drops or reorders a record. DUP-004 is
# a probable signature and routes to human review; COMPLETE-003 is a
# descriptive diagnostic carried forward as an analysis review item.
#
# COMPLETE-003 is a dataset-level comparison. The partitioned runner adds up
# the per-bucket counts from complete003_stratum_counts() and calls
# complete003_findings_from_counts() once, after the last bucket; the
# in-memory runner calls both on all its records. Both give the same result.

CGM_SHIFT_MISSINGNESS_RULE_IDS <- c("DUP-004", "COMPLETE-003")

CGM_SHIFT_MISSINGNESS_REASONS <- list(
  "DUP-004" = "A run of readings recurs with identical values after a fixed time shift.",
  "COMPLETE-003" = "The risk that a gap starts after a reading differs in this stratum from the overall risk (diagnostic signal); descriptive, not a cause."
)

COMPLETE003_AUDIT_VARIABLES <- c(
  "preceding_glucose_range", "hour_utc", "time_period_utc", "preceding_rate_band"
)

# Every DUP-004 checklist parameter the reference handler accepts is passed
# through, so a change in the checklist changes what the audit detects.
cgm_dup004_arguments <- function(rule_by_id) {
  p <- rule_by_id[["DUP-004"]]$parameters %||% list()
  arguments <- list(
    minimum_sequence_length = p$minimum_sequence_length,
    minimum_value_agreement = p$minimum_value_agreement,
    candidate_shift_minutes = if (!is.null(p$candidate_shift_minutes)) unlist(p$candidate_shift_minutes),
    expected_interval_minutes = p$expected_interval_minutes,
    interval_tolerance_seconds = p$interval_tolerance_seconds,
    require_non_overlapping_windows = p$require_non_overlapping_windows,
    search_any_shift = p$search_any_shift,
    any_shift_minimum_sequence_length = p$any_shift_minimum_sequence_length,
    censored_values = if (!is.null(p$censored_values_mg_dl)) unlist(p$censored_values_mg_dl),
    minimum_distinct_values = p$minimum_distinct_values,
    maximum_window_repeats = p$maximum_window_repeats
  )
  arguments <- arguments[!vapply(arguments, is.null, logical(1))]
  arguments[intersect(names(arguments), names(formals(detect_fixed_shift_sequences)))]
}

# records: analysis_records from detect_cgm_sequence_rules() (patient_id,
# t in seconds, glucose, source_order, and the id columns).
detect_dup004_audit <- function(records, rule_by_id, id_columns) {
  empty <- data.table::data.table(
    patient_id = character(),
    timestamp = as.POSIXct(character(), tz = "UTC"),
    group_records = numeric(),
    original_value = character(),
    corrected_value = character()
  )
  if (!nrow(records)) return(list(findings = empty, not_assessed = 0L))
  # The reference handler needs one reading per participant timestamp; a
  # participant whose readings still share a timestamp is not assessed.
  tied <- unique(records$patient_id[duplicated(records[, .(patient_id, t)])])
  assessable <- records[!patient_id %in% tied]
  if (!nrow(assessable)) return(list(findings = empty, not_assessed = length(tied)))
  found <- do.call(detect_fixed_shift_sequences, c(
    list(
      data = data.frame(
        patient_id = assessable$patient_id,
        timestamp = as.POSIXct(assessable$t, origin = "1970-01-01", tz = "UTC"),
        glucose = assessable$glucose,
        stringsAsFactors = FALSE
      ),
      patient_col = "patient_id",
      timestamp_col = "timestamp",
      glucose_col = "glucose"
    ),
    cgm_dup004_arguments(rule_by_id)
  ))
  if (!nrow(found)) return(list(findings = empty, not_assessed = length(tied)))
  found <- data.table::as.data.table(found)
  # One finding per repeated run, anchored at the first reading of the copy
  # (the later window), with the record identifiers of that reading.
  first_copy <- assessable[found[, .(patient_id, t = as.numeric(candidate_start))],
                           on = .(patient_id, t), mult = "first"]
  findings <- first_copy[, c("patient_id", id_columns), with = FALSE]
  findings[, timestamp := found$candidate_start]
  # Records in both windows, each counted once per participant even when
  # findings overlap (a block repeated three times gives three pairs).
  counted <- new.env()
  findings[, group_records := vapply(seq_len(nrow(found)), function(i) {
    f <- found[i]
    times <- assessable[patient_id == f$patient_id &
      ((t >= as.numeric(f$reference_start) & t <= as.numeric(f$reference_end)) |
         (t >= as.numeric(f$candidate_start) & t <= as.numeric(f$candidate_end))), t]
    key <- paste(f$patient_id, times)
    fresh <- key[!vapply(key, exists, logical(1), envir = counted, inherits = FALSE)]
    for (k in fresh) assign(k, TRUE, envir = counted)
    as.numeric(length(fresh))
  }, numeric(1))]
  findings[, original_value := sprintf(
    "shift %s min; %d readings from %s repeat from %s",
    format(found$estimated_shift_minutes, trim = TRUE),
    as.integer(found$aligned_pair_count),
    format(found$reference_start, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    format(found$candidate_start, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )]
  findings[, corrected_value := NA_character_]
  list(findings = findings[], not_assessed = length(tied))
}

# Additive per-stratum counts for one set of complete participants.
complete003_stratum_counts <- function(records, config) {
  empty <- data.table::data.table(
    variable = character(), level = character(), eligible_transitions = numeric(),
    participants = numeric(), gap_onsets = numeric(), missing_expected_slots = numeric(),
    patient_risk_sum = numeric()
  )
  if (!nrow(records)) return(list(counts = empty, assessed = 0L, not_assessed = 0L))
  working <- data.table::data.table(
    patient_id = records$patient_id,
    timestamp = as.POSIXct(records$t, origin = "1970-01-01", tz = "UTC"),
    glucose_mg_dl = records$glucose
  )
  # The reference code needs one usable reading per participant and canonical
  # bin. A participant with two readings in one bin (BIN-001) is not assessed.
  bins <- canonical_bin_start(working$timestamp, config$analysis$binning)
  collided <- unique(working$patient_id[duplicated(data.table::data.table(working$patient_id, bins))])
  working <- working[!patient_id %in% collided]
  assessed <- data.table::uniqueN(working$patient_id)
  if (!nrow(working)) {
    return(list(counts = empty, assessed = 0L, not_assessed = length(collided)))
  }
  transitions <- data.table::as.data.table(build_complete003_gap_transitions(
    as.data.frame(working), config,
    patient_col = "patient_id", timestamp_col = "timestamp", glucose_col = "glucose_mg_dl"
  )$transitions)
  if (!nrow(transitions)) {
    return(list(counts = empty, assessed = assessed, not_assessed = length(collided)))
  }
  counts <- data.table::rbindlist(lapply(COMPLETE003_AUDIT_VARIABLES, function(variable) {
    level <- as.character(transitions[[variable]])
    level[is.na(level) | !nzchar(level)] <- "missing"
    w <- data.table::data.table(
      patient_id = transitions$patient_id, level = level,
      gap = as.numeric(transitions$gap_onset),
      missing = as.numeric(transitions$missing_expected_slots)
    )
    per_patient <- w[, .(n = .N, gaps = sum(gap), missing = sum(missing)), by = .(level, patient_id)]
    per_patient[, .(
      variable = variable,
      eligible_transitions = sum(n),
      participants = .N,
      gap_onsets = sum(gaps),
      missing_expected_slots = sum(missing),
      patient_risk_sum = sum(gaps / n)
    ), by = level]
  }), use.names = TRUE)
  data.table::setcolorder(counts, names(empty))
  list(counts = counts, assessed = assessed, not_assessed = length(collided))
}

# Strata with a diagnostic signal, computed as summarise_complete003_gap_risk()
# does, from counts summed over all participants.
complete003_findings_from_counts <- function(counts, config) {
  normalized <- validate_complete003_parameters(config$analysis$complete003_selective_missingness)
  empty <- data.table::data.table(
    patient_id = character(), timestamp = as.POSIXct(character(), tz = "UTC"),
    group_records = numeric(), original_value = character(), corrected_value = character()
  )
  if (!nrow(counts)) return(list(findings = empty, strata = counts[0]))
  strata <- counts[, .(
    eligible_transitions = sum(eligible_transitions),
    participants = sum(participants),
    gap_onsets = sum(gap_onsets),
    missing_expected_slots = sum(missing_expected_slots),
    patient_risk_sum = sum(patient_risk_sum)
  ), by = .(variable, level)]
  overall <- strata[variable == COMPLETE003_AUDIT_VARIABLES[[1]],
                    100 * sum(gap_onsets) / sum(eligible_transitions)]
  strata[, gap_onset_risk_pct := 100 * gap_onsets / eligible_transitions]
  strata[, overall_risk_pct := overall]
  strata[, risk_difference_vs_overall_pp := gap_onset_risk_pct - overall]
  strata[, risk_ratio_vs_overall := if (overall > 0) gap_onset_risk_pct / overall else NA_real_]
  strata[, patient_equal_weight_risk_pct := 100 * patient_risk_sum / participants]
  strata[, signal_eligible := eligible_transitions >= normalized$minimum_stratum_transitions &
           !(variable == "preceding_rate_band" & level == "not_estimable")]
  strata[, diagnostic_signal := signal_eligible &
           abs(risk_difference_vs_overall_pp) >= normalized$minimum_absolute_risk_difference_pp &
           !is.na(risk_ratio_vs_overall) &
           (risk_ratio_vs_overall <= normalized$risk_ratio_lower |
              risk_ratio_vs_overall >= normalized$risk_ratio_upper)]
  data.table::setorder(strata, variable, level)
  signals <- strata[diagnostic_signal == TRUE]
  if (!nrow(signals)) return(list(findings = empty, strata = strata))
  findings <- data.table::data.table(
    patient_id = NA_character_,
    timestamp = as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"),
    # Dataset-level comparison: strata overlap, so no record count is summed.
    group_records = 0,
    original_value = sprintf(
      "%s = %s: gap risk %.1f%% vs %.1f%% overall (%d transitions, %d participants)",
      signals$variable, signals$level, signals$gap_onset_risk_pct, overall,
      as.integer(signals$eligible_transitions), as.integer(signals$participants)
    ),
    corrected_value = NA_character_
  )
  list(findings = findings, strata = strata)
}

cgm_shift_missingness_status_text <- function(rule_id, found, not_assessed = 0L,
                                              assessed = NA_integer_) {
  base <- switch(
    rule_id,
    "DUP-004" = if (found) "Runs of readings repeated with a fixed time shift were detected; they are reported for review, not removed." else "No run of readings repeated with a fixed time shift was detected.",
    "COMPLETE-003" = paste(
      if (found) "Gap risk differs by stratum beyond the diagnostic thresholds; carried to sensitivity analysis." else "No stratum met the diagnostic-signal thresholds.",
      "Strata compared: preceding glucose range, UTC hour and period, preceding rate of change; censor state, device and source time zone are not compared by the audit."
    )
  )
  if (rule_id == "COMPLETE-003" && !is.na(assessed) && assessed == 0L) {
    return(paste0(
      "Not assessed: no participant had one reading per five-minute bin after copies, conflicts and out-of-range values were set aside",
      if (not_assessed > 0) paste0(" (", not_assessed, " participant(s) with a bin holding more than one reading; see BIN-001)") else "",
      ". No record was changed."
    ))
  }
  if (rule_id == "COMPLETE-003" && !is.na(assessed)) {
    base <- paste0(base, " ", assessed, " participant(s) assessed.")
  }
  if (not_assessed > 0) {
    base <- paste0(
      base, " ", not_assessed, " participant(s) were not assessed because ",
      if (rule_id == "DUP-004") "readings still shared a timestamp." else "a five-minute bin still held more than one reading (see BIN-001)."
    )
  }
  paste(base, "Evaluated after exact copies, same-time conflicts, two-clock conflicts and out-of-range values were set aside; detection only, no record was changed.")
}

cgm_shift_missingness_coverage <- function(rule_id, not_assessed = 0L, assessed = NA_integer_) {
  if (!is.na(assessed) && assessed == 0L) return("not_executed")
  if (rule_id == "COMPLETE-003") return("partial")
  if (not_assessed > 0) "partial" else "full"
}

# Result status for COMPLETE-003: skipped when no participant could be
# assessed, so that "no signal" is never reported for data that were not
# examined.
complete003_result_status <- function(found, assessed) {
  if (assessed == 0L) "skipped" else if (found) "warning" else "passed"
}

# Entries that the audit reports as not executed because they are checked
# elsewhere, not because code is missing. The audit names where, instead of
# the generic "No handler is available".
CGM_RULES_CHECKED_OUTSIDE_AUDIT <- list(
  "ANALYSIS-001" = "Checked outside the audit: binning rules are compared across pipeline stages by analysis/scripts/validate_cgm_configuration.R; one audit run has no stages to compare.",
  "ANALYSIS-002" = "Checked outside the audit: a resampled or interpolated dataset is compared with its raw readings by detect_interpolation_across_gaps() (analysis/R/cgm_interpolation_checks.R); the audit input has no interpolated values.",
  "PROV-003" = "Checked outside the audit: run the same step twice and compare the two output folders with analysis/scripts/check_idempotence.R.",
  "PRIVACY-001" = "Checked outside the audit: run analysis/scripts/preflight_release_privacy.R on the files to be shared, before they are released."
)

label_rules_checked_outside_audit <- function(summary_rows) {
  for (id in intersect(names(CGM_RULES_CHECKED_OUTSIDE_AUDIT), summary_rows$rule_id)) {
    summary_rows[rule_id == id & grepl("No handler is available", status_reason, fixed = TRUE),
                 status_reason := CGM_RULES_CHECKED_OUTSIDE_AUDIT[[id]]]
  }
  invisible(summary_rows)
}
