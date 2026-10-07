# COMPLETE-002: participant coverage of a declared analysis window.
#
# The dataset profile declares the window, for example
#   analysis_window:
#     days: 14
#     anchor: first_reading
# Each participant's window starts at that participant's first reading with a
# valid timestamp and lasts `days` days (the same anchor as the patient-level
# impact module). Coverage is the share of the expected readings
# (days x 1440 / nominal interval) that are present, counted as occupied
# cadence slots from the window start, so duplicated readings cannot raise it
# above 100%. The rule reports participants below the threshold; it never
# excludes records (default action sensitivity_analysis).

COMPLETE002_REASON_PREFIX <- "Coverage of the declared analysis window is below "

complete002_window <- function(dataset_profile) {
  window <- dataset_profile$analysis_window
  if (is.null(window)) return(NULL)
  days <- suppressWarnings(as.numeric(window$days))
  anchor <- as.character(window$anchor %||% "first_reading")
  if (length(days) != 1L || !is.finite(days) || days <= 0) {
    stop("analysis_window.days must be one positive number.", call. = FALSE)
  }
  if (!identical(anchor, "first_reading")) {
    stop("analysis_window.anchor must be `first_reading`.", call. = FALSE)
  }
  list(days = days, anchor = anchor)
}

compute_window_coverage <- function(temporal, window_days, interval_minutes) {
  empty <- data.table::data.table(
    patient_id = character(),
    timestamp = as.POSIXct(character(), tz = "UTC"),
    window_end = as.POSIXct(character(), tz = "UTC"),
    records_in_window = integer(),
    observed_slots = integer(),
    expected_slots = numeric(),
    coverage_pct = numeric()
  )
  if (!nrow(temporal)) return(empty)
  step <- interval_minutes * 60
  expected <- window_days * 1440 / interval_minutes
  d <- data.table::data.table(
    patient_id = as.character(temporal$patient_id),
    t = as.numeric(temporal$timestamp)
  )[!is.na(t)]
  if (!nrow(d)) return(empty)
  out <- d[, {
    start <- min(t)
    end <- start + window_days * 86400
    inside <- t[t < end]
    slots <- unique(floor((inside - start) / step))
    .(
      timestamp = as.POSIXct(start, origin = "1970-01-01", tz = "UTC"),
      window_end = as.POSIXct(end, origin = "1970-01-01", tz = "UTC"),
      records_in_window = length(inside),
      observed_slots = length(slots),
      expected_slots = expected,
      coverage_pct = 100 * min(length(slots), expected) / expected
    )
  }, by = patient_id]
  out[]
}

complete002_original_value <- function(coverage) {
  sprintf(
    "coverage_pct=%.1f; readings=%d of %s expected",
    coverage$coverage_pct, coverage$observed_slots,
    format(coverage$expected_slots, trim = TRUE)
  )
}
