# ANALYSIS-002: interpolation across gaps that are too long or across a
# sensor/session boundary.
#
# Two tools:
#   gap_aware_grid()                    resamples onto a regular grid without
#                                       ever crossing such a gap (the method
#                                       of the AI-READI metric-estimand
#                                       sensitivity analysis);
#   detect_interpolation_across_gaps()  audits any derived (resampled or
#                                       imputed) series against the raw
#                                       readings and reports values that
#                                       could only have been made by
#                                       interpolating across such a gap.
# Neither changes the raw data.

interpolation_gap_rule <- function(rule_by_id = NULL) {
  parameters <- rule_by_id[["ANALYSIS-002"]]$parameters %||% list()
  as.numeric(parameters$maximum_interpolation_gap_minutes %||% 15)
}

# Returns one row per grid point: patient_id, segment, timestamp,
# glucose_mg_dl and observed (TRUE when the grid point is a raw reading).
gap_aware_grid <- function(data, patient_col, timestamp_col, glucose_col,
                           interval_minutes = 5, max_gap_minutes = 15,
                           session_col = NULL) {
  d <- data.table::data.table(
    patient_id = as.character(data[[patient_col]]),
    t = as.numeric(data[[timestamp_col]]),
    glucose = as.numeric(data[[glucose_col]]),
    session = if (is.null(session_col)) "all" else as.character(data[[session_col]])
  )[!is.na(t) & is.finite(glucose)]
  data.table::setorder(d, patient_id, t)
  step <- interval_minutes * 60
  d[, gap_minutes := c(NA_real_, diff(t)) / 60, by = patient_id]
  d[, segment := cumsum(
    is.na(gap_minutes) | gap_minutes > max_gap_minutes | gap_minutes <= 0 |
      session != data.table::shift(session, fill = session[[1L]])
  ), by = patient_id]
  grid <- d[, {
    if (.N == 1L) {
      list(t = t, glucose = glucose, observed = TRUE)
    } else {
      grid_t <- seq(t[[1L]], t[[.N]], by = step)
      list(
        t = grid_t,
        glucose = stats::approx(t, glucose, xout = grid_t, method = "linear",
                                rule = 1, ties = "ordered")$y,
        observed = grid_t %in% t
      )
    }
  }, by = .(patient_id, segment)]
  grid[, timestamp := as.POSIXct(t, origin = "1970-01-01", tz = "UTC")]
  grid[is.finite(glucose), .(patient_id, segment, timestamp,
                             glucose_mg_dl = glucose, observed)]
}

# raw: the readings the derived series was built from; derived: the
# resampled or imputed series. A derived value at a raw reading's timestamp
# is observed. Any other derived value is interpolated between the raw
# readings either side of it; it is reported when that gap is longer than
# max_gap_minutes, when the two readings belong to different sessions, or
# when there is no reading on one side (extrapolation).
detect_interpolation_across_gaps <- function(raw, derived,
                                             patient_col = "patient_id",
                                             timestamp_col = "timestamp",
                                             derived_glucose_col = "glucose_mg_dl",
                                             max_gap_minutes = 15,
                                             session_col = NULL) {
  r <- data.table::data.table(
    patient_id = as.character(raw[[patient_col]]),
    t = as.numeric(raw[[timestamp_col]]),
    session = if (is.null(session_col)) "all" else as.character(raw[[session_col]])
  )[!is.na(t)]
  data.table::setorder(r, patient_id, t)
  v <- data.table::data.table(
    patient_id = as.character(derived[[patient_col]]),
    t = as.numeric(derived[[timestamp_col]]),
    glucose = as.numeric(derived[[derived_glucose_col]])
  )[!is.na(t) & is.finite(glucose)]
  empty <- data.table::data.table(
    patient_id = character(),
    timestamp = as.POSIXct(character(), tz = "UTC"),
    previous_reading = as.POSIXct(character(), tz = "UTC"),
    next_reading = as.POSIXct(character(), tz = "UTC"),
    gap_minutes = numeric(),
    reason = character()
  )
  if (!nrow(v)) return(empty)
  flagged <- v[, {
    raw_t <- r$t[r$patient_id == .BY$patient_id]
    raw_session <- r$session[r$patient_id == .BY$patient_id]
    before <- findInterval(t, raw_t)                  # last raw index <= t
    observed <- before > 0L & raw_t[pmax(before, 1L)] == t
    after <- before + 1L
    has_before <- before > 0L
    has_after <- after <= length(raw_t)
    previous_t <- ifelse(has_before, raw_t[pmax(before, 1L)], NA_real_)
    next_t <- ifelse(has_after, raw_t[pmin(after, length(raw_t))], NA_real_)
    gap <- (next_t - previous_t) / 60
    other_session <- has_before & has_after &
      raw_session[pmax(before, 1L)] != raw_session[pmin(after, length(raw_t))]
    reason <- data.table::fcase(
      observed, NA_character_,
      !has_before | !has_after, "extrapolated beyond the raw readings",
      other_session, "interpolated across a sensor or session boundary",
      gap > max_gap_minutes, sprintf("interpolated across a %.1f-minute gap", gap),
      default = NA_character_
    )
    list(t = t, previous_t = previous_t, next_t = next_t, gap = gap,
         reason = reason)
  }, by = patient_id][!is.na(reason)]
  if (!nrow(flagged)) return(empty)
  to_time <- function(x) as.POSIXct(x, origin = "1970-01-01", tz = "UTC")
  flagged[, .(patient_id, timestamp = to_time(t), previous_reading = to_time(previous_t),
              next_reading = to_time(next_t), gap_minutes = gap, reason)]
}
