# FILE-003 row-level screen: a sustained run of readings that fit the other
# glucose unit inside a file declared in one unit (for example the last days
# of an export written in mmol/L under a mg/dL header).
#
# A device that reports mg/dL cannot return values between its analytical
# minimum and maximum divided by 18 (about 2.2 to 22.3) for an hour at a time:
# it reports Low below its minimum. Likewise a device that reports mmol/L
# cannot return 39 to 401. A run of at least `min_run` consecutive readings in
# that range is therefore flagged for human review.
#
# Detection only. The unit of the flagged readings is not inferred and nothing
# is converted (rule_evidence_basis.yaml: the value range alone must not be
# used to infer an undocumented unit); a reviewer decides.

FILE003_UNIT_SWITCH_REASON <- paste(
  "Run of consecutive readings whose values fit the other glucose unit;",
  "possible unit change within the file. Not converted; review required."
)

# records: patient_id, timestamp (POSIXct), raw_value (numeric as written in
# the declared unit; NA for censored, missing or unparseable readings),
# source_order, and the record identifier columns named in id_columns.
detect_unit_switch_runs <- function(records,
                                    declared_unit_is_mmol,
                                    analytical_min_mg_dl,
                                    analytical_max_mg_dl,
                                    min_run = 12L,
                                    multiplier = 18,
                                    id_columns = character()) {
  empty <- data.table::data.table(
    patient_id = character(),
    timestamp = as.POSIXct(character(), tz = "UTC"),
    run_end = as.POSIXct(character(), tz = "UTC"),
    group_records = numeric(),
    original_value = character()
  )
  if (!is.finite(analytical_min_mg_dl) || !is.finite(analytical_max_mg_dl)) {
    return(empty)
  }
  d <- data.table::as.data.table(records)[
    !is.na(timestamp) & is.finite(raw_value)
  ]
  if (!nrow(d)) return(empty)
  if (declared_unit_is_mmol) {
    lower <- analytical_min_mg_dl
    upper <- analytical_max_mg_dl
    other_unit <- "mg/dL"
  } else {
    lower <- analytical_min_mg_dl / multiplier
    upper <- analytical_max_mg_dl / multiplier
    other_unit <- "mmol/L"
  }
  data.table::setorder(d, patient_id, timestamp, source_order)
  d[, fits_other := raw_value >= lower & raw_value <= upper]
  if (!any(d$fits_other)) return(empty)
  d[, run_id := data.table::rleid(patient_id, fits_other)]
  runs <- d[fits_other == TRUE, c(
    .SD[1L, id_columns, with = FALSE],
    list(
      timestamp = timestamp[[1L]],
      run_end = timestamp[[.N]],
      group_records = as.numeric(.N),
      low = min(raw_value),
      high = max(raw_value)
    )
  ), by = .(patient_id, run_id)][group_records >= min_run]
  if (!nrow(runs)) return(empty)
  runs[, original_value := sprintf(
    "%d consecutive readings from %s to %s, values %s to %s (fit %s)",
    as.integer(group_records),
    format(timestamp, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    format(run_end, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    format(low), format(high), other_unit
  )]
  runs[, c("run_id", "low", "high") := NULL]
  runs[]
}

file003_status_text <- function(unit_supported, unit_is_mmol, switch_runs,
                                screen_executed, min_run) {
  if (!unit_supported) {
    return("The declared glucose unit is unsupported; value checks are not interpretable and row-level unit variation was not testable.")
  }
  declared <- if (unit_is_mmol) {
    "The audit view standardized the single declared mmol/L unit to mg/dL"
  } else {
    "The single declared glucose unit is mg/dL"
  }
  screen <- if (!screen_executed) {
    "the row-level unit screen needs device-profile analytical bounds and was not executed"
  } else if (switch_runs > 0) {
    paste0(
      switch_runs, " run(s) of ", min_run,
      " or more consecutive readings fit the other unit; possible unit change within the file, routed to review"
    )
  } else {
    paste0(
      "no run of ", min_run,
      " or more consecutive readings fit the other unit"
    )
  }
  paste0(declared, "; ", screen, ".")
}
