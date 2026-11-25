# Sequence-dependent CGM quality rules for the audit runners:
#   TIME-003  timestamp earlier than the row before it in source order
#   DUP-002   one display-time bin mapped to several system-time bins
#   DUP-003   one system-time bin mapped to several display-time bins
#   TIME-004  latest reading of a bin whose readings span 297 to under 300 s
#   BIN-001   more than one reading left in a bin after the TIME-004 shift
#   VALUE-005 Low/High code with no supporting reading near the cap
#
# The detection logic and its order follow analysis/R/reference_detectors.R,
# which produced the manuscript's public-dataset counts (VHA order: exact
# copies, same-time conflicts, two-clock conflicts and out-of-range values are
# set aside before TIME-004, BIN-001 and VALUE-005 are evaluated). Exact copies
# and same-time conflicts use the same keys as DUP-001 and VALUE-001 in the
# audit runners: participant, display time and, when mapped, system time.
#
# Detection only. Nothing here changes, drops or reorders a record: every
# finding is written to the audit and, because none of these rules is in the
# automatic cleaning envelope, routes to human review.

CGM_SEQUENCE_RULE_IDS <- c(
  "TIME-003", "DUP-002", "DUP-003", "TIME-004", "BIN-001", "VALUE-005"
)

# Parameters come from the checklist entries, with the device profile's
# analytical bounds for the out-of-range exclusion that precedes the
# sequence checks.
cgm_sequence_rule_parameters <- function(rule_by_id, analytical_min = NA_real_,
                                         analytical_max = NA_real_,
                                         system_time_anchors_bins = TRUE) {
  parameter <- function(rule_id, name, default) {
    value <- rule_by_id[[rule_id]]$parameters[[name]]
    if (is.null(value)) default else value
  }
  value005 <- rule_by_id[["VALUE-005"]]$parameters %||% list()
  boundary <- unlist(value005$boundary_values_mg_dl %||% list(39, 401))
  cap <- value005$cap_reference_mg_dl %||% list(low = 40, high = 400)
  list(
    bin_seconds = 60 * as.numeric(parameter("BIN-001", "bin_minutes", 5)),
    dual_clock_bin_seconds = 60 * as.numeric(parameter("DUP-002", "bin_minutes", 5)),
    near_boundary_min_seconds = as.numeric(parameter("TIME-004", "minimum_span_seconds", 297)),
    near_boundary_max_seconds = as.numeric(parameter("TIME-004", "maximum_span_seconds_exclusive", 300)),
    low_code = min(boundary),
    high_code = max(boundary),
    cap_low = as.numeric(cap$low),
    cap_high = as.numeric(cap$high),
    cap_distance = as.numeric(value005$cap_distance_mg_dl %||% 60),
    neighbor_window_seconds = 60 * as.numeric(value005$neighbor_window_minutes_each_side %||% 15),
    valid_neighbor_min = as.numeric(value005$valid_neighbor_min_mg_dl %||% min(boundary)),
    valid_neighbor_max = as.numeric(value005$valid_neighbor_max_mg_dl %||% max(boundary)),
    analytical_min = as.numeric(analytical_min),
    analytical_max = as.numeric(analytical_max),
    # FALSE when the second clock cannot group readings into bins, for
    # example a transmitter counter that restarts (time.system_time_anchors_bins
    # in the dataset profile). DUP-002 still runs; DUP-003 is not run.
    system_time_anchors_bins = !identical(system_time_anchors_bins, FALSE)
  )
}

format_sequence_time <- function(seconds) {
  format(
    as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC"),
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  )
}

# records: one row per record with a valid participant identifier, columns
#   patient_id, timestamp (POSIXct; NA when unparseable), glucose (numeric
#   mg/dL; NA when not usable), source_order (numeric acquisition order), the
#   record identifier columns named in id_columns, and optionally system_time
#   (POSIXct; the device system clock).
# Returns a list with one data.table of findings per rule (columns
# patient_id, timestamp, the id columns, group_records, original_value,
# corrected_value) and `executed`, a named logical saying which rules could
# run on these data.
detect_cgm_sequence_rules <- function(records, parameters, id_columns) {
  d <- data.table::copy(data.table::as.data.table(records))
  has_system <- "system_time" %in% names(d) && any(!is.na(d$system_time))
  system_anchor <- has_system && !identical(parameters$system_time_anchors_bins, FALSE)
  d[, t := as.numeric(timestamp)]
  d[, s := if (has_system) as.numeric(system_time) else NA_real_]
  d[, usable := !is.na(t) & is.finite(glucose)]
  step <- parameters$bin_seconds
  keep <- c("patient_id", id_columns)
  empty <- function() {
    data.table::data.table(
      patient_id = character(),
      timestamp = as.POSIXct(character(), tz = "UTC"),
      group_records = numeric(),
      original_value = character(),
      corrected_value = character()
    )
  }
  as_finding <- function(x, seconds, group_records = 1, original = NA_character_,
                         corrected = NA_character_) {
    if (!nrow(x)) return(empty())
    out <- x[, keep, with = FALSE]
    out[, timestamp := as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC")]
    out[, group_records := as.numeric(group_records)]
    out[, original_value := as.character(original)]
    out[, corrected_value := as.character(corrected)]
    out[]
  }
  findings <- list()

  # Grouped steps below are vectorized over sorted data (run lengths and
  # joins) so that they scale to tens of millions of rows.
  run_lengths <- function(...) {
    id <- data.table::rleid(...)
    lengths <- tabulate(id)
    list(id = id, size = lengths[id])
  }
  flag_groups_with_several <- function(rows, group_columns, value_column) {
    # TRUE for rows of `rows` whose group holds more than one distinct value.
    pairs <- unique(d[rows, c(group_columns, value_column), with = FALSE])
    several <- unique(pairs[duplicated(pairs, by = group_columns), group_columns, with = FALSE])
    flag <- logical(length(rows))
    if (nrow(several)) {
      several[, hit := TRUE]
      flag <- !is.na(several[d[rows, group_columns, with = FALSE], hit, on = group_columns])
    }
    flag
  }

  # TIME-003: in acquisition order, a timestamp earlier than the row before it.
  data.table::setorder(d, patient_id, source_order)
  same_patient <- d$patient_id == data.table::shift(d$patient_id)
  d[, previous_t := data.table::fifelse(same_patient %in% TRUE, data.table::shift(t), NA_real_)]
  back <- d[!is.na(t) & !is.na(previous_t) & t < previous_t]
  findings[["TIME-003"]] <- as_finding(
    back, back$t,
    original = paste0("previous row ", format_sequence_time(back$previous_t))
  )

  # Exact copies and same-time conflicts, keyed as DUP-001 and VALUE-001 are:
  # participant, display time and system time (all NA when only one clock is
  # mapped, which leaves the key at participant and display time).
  usable_rows <- which(d$usable)
  d[, copy := FALSE]
  d[usable_rows, copy := duplicated(d[usable_rows, .(patient_id, t, s, glucose)])]
  d[, conflict := FALSE]
  d[usable_rows, conflict := flag_groups_with_several(usable_rows, c("patient_id", "t", "s"), "glucose")]

  # DUP-002 / DUP-003: two clocks that disagree at the level of bins.
  d[, clash_display := FALSE]
  d[, clash_system := FALSE]
  if (has_system) {
    clock_step <- parameters$dual_clock_bin_seconds
    d[, display_bin := floor(t / clock_step)]
    d[, system_bin := floor(s / clock_step)]
    both <- which(d$usable & !is.na(d$s))
    d[both, clash_display := flag_groups_with_several(both, c("patient_id", "display_bin"), "system_bin")]
    if (system_anchor) {
      d[both, clash_system := flag_groups_with_several(both, c("patient_id", "system_bin"), "display_bin")]
    }
    group_finding <- function(flag, group_by, span_of, label) {
      g <- d[get(flag) == TRUE]
      if (!nrow(g)) return(empty())
      data.table::setorder(g, patient_id, source_order)
      g <- g[, c(
        .SD[1L, keep[-1L], with = FALSE],
        list(
          first_t = min(t),
          n = .N,
          span_hours = (max(get(span_of)) - min(get(span_of))) / 3600
        )
      ), by = c("patient_id", group_by)]
      as_finding(
        g, g$first_t, g$n,
        original = sprintf("%s span %.2f h", label, g$span_hours)
      )
    }
    findings[["DUP-002"]] <- group_finding("clash_display", "display_bin", "s", "system-time")
    findings[["DUP-003"]] <- if (system_anchor) {
      group_finding("clash_system", "system_bin", "t", "display-time")
    } else empty()
  } else {
    findings[["DUP-002"]] <- empty()
    findings[["DUP-003"]] <- empty()
  }

  # Out-of-range values (VALUE-004) are set aside before the sequence checks.
  d[, out_of_bound := FALSE]
  if (is.finite(parameters$analytical_min) && is.finite(parameters$analytical_max)) {
    d[usable == TRUE, out_of_bound := glucose < parameters$analytical_min |
        glucose > parameters$analytical_max]
  }

  r <- d[usable & !copy & !conflict & !clash_display & !clash_system & !out_of_bound]
  data.table::setorder(r, patient_id, t, source_order)
  # VALUE-005 follows timestamp_tie_policy: stop. A participant with readings
  # that still share a timestamp here is not assessed for VALUE-005.
  tied_patients <- unique(r$patient_id[duplicated(r[, .(patient_id, t)])])

  # TIME-004: the latest reading of a bin whose readings span 297 to < 300 s.
  # r is sorted by participant and time, so the first and last reading of a
  # bin are the first and last row of its run.
  r[, bin := floor(t / step)]
  bins <- run_lengths(r$patient_id, r$bin)
  last_row <- cumsum(tabulate(bins$id))[bins$id]
  first_row <- last_row - bins$size + 1L
  r[, `:=`(
    n_bin = bins$size,
    span = t[last_row] - t[first_row],
    latest = t == t[last_row]
  )]
  r[, near := n_bin > 1L & span >= parameters$near_boundary_min_seconds &
      span < parameters$near_boundary_max_seconds & latest]
  near <- r[near == TRUE]
  findings[["TIME-004"]] <- as_finding(
    near, near$t,
    original = format_sequence_time(near$t),
    corrected = format_sequence_time(near$t + (step - near$span))
  )

  # BIN-001: bins that still hold more than one reading after that shift.
  # A shifted reading is the last of its bin and moves into the next one, so
  # bin_after stays in time order and runs still identify bins.
  r[, bin_after := bin + as.integer(near)]
  r[, n_after := run_lengths(patient_id, bin_after)$size]
  crowded <- r[n_after > 1L]
  if (nrow(crowded)) {
    data.table::setorder(crowded, patient_id, source_order)
    crowded <- crowded[, c(
      .SD[1L, keep[-1L], with = FALSE],
      list(n = .N, low = min(glucose), high = max(glucose))
    ), by = .(patient_id, bin_after)]
    findings[["BIN-001"]] <- as_finding(
      crowded, crowded$bin_after * step, crowded$n,
      original = paste0(crowded$low, " to ", crowded$high)
    )
  } else {
    findings[["BIN-001"]] <- empty()
  }

  # VALUE-005: a Low/High code with no other reading within the window that
  # is a valid value within the cap distance of the corresponding cap.
  window <- parameters$neighbor_window_seconds
  assessable <- r[!patient_id %in% tied_patients]
  isolated <- function(code, lower, upper) {
    candidates <- assessable[glucose == code]
    if (!nrow(candidates)) return(candidates)
    support <- assessable[glucose >= lower & glucose <= upper, .(patient_id, t)]
    data.table::setkey(support, patient_id, t)
    candidates[, supporting := {
      times <- support[.(.BY$patient_id), t, nomatch = NULL]
      within <- findInterval(t + window, times) -
        findInterval(t - window, times, left.open = TRUE)
      within - 1L  # the candidate itself lies inside its own support range
    }, by = patient_id]
    candidates[supporting <= 0L]
  }
  low <- isolated(
    parameters$low_code,
    max(parameters$valid_neighbor_min, parameters$low_code),
    min(parameters$valid_neighbor_max, parameters$cap_low + parameters$cap_distance)
  )
  high <- isolated(
    parameters$high_code,
    max(parameters$valid_neighbor_min, parameters$cap_high - parameters$cap_distance),
    min(parameters$valid_neighbor_max, parameters$high_code)
  )
  both_codes <- data.table::rbindlist(list(low, high), fill = TRUE)
  findings[["VALUE-005"]] <- as_finding(
    both_codes, both_codes$t, original = both_codes$glucose
  )

  list(
    findings = findings,
    executed = c(
      "TIME-003" = TRUE,
      "DUP-002" = has_system,
      "DUP-003" = system_anchor,
      "TIME-004" = TRUE,
      "BIN-001" = TRUE,
      "VALUE-005" = TRUE
    ),
    value005_participants_not_assessed = length(tied_patients),
    # The records the later checks use (DUP-004, COMPLETE-003; see
    # cgm_shift_and_missingness_rules.R), in participant and time order.
    analysis_records = r[, c("patient_id", "t", "glucose", "source_order", id_columns), with = FALSE]
  )
}

# Status text shared by both audit runners.
CGM_SEQUENCE_RULE_REASONS <- list(
  "TIME-003" = "Timestamp is earlier than the preceding record in source acquisition order.",
  "DUP-002" = "One display-time bin maps to more than one system-time bin.",
  "DUP-003" = "One system-time bin maps to more than one display-time bin.",
  "TIME-004" = "Latest reading of a bin whose readings span 297 to under 300 seconds; proposed shift to the next bin boundary.",
  "BIN-001" = "More than one reading remains in a five-minute bin after the near-boundary shift.",
  "VALUE-005" = "Low or High code without a supporting reading near the cap within the neighbor window."
)

cgm_sequence_rule_scope <- function(rule_id) {
  switch(
    rule_id,
    "DUP-002" = "conflict_group",
    "DUP-003" = "conflict_group",
    "BIN-001" = "within_bin_group",
    "record"
  )
}

cgm_sequence_rule_status_text <- function(rule_id, found, executed,
                                          value005_not_assessed = 0,
                                          system_clock_mapped = FALSE) {
  if (!executed) {
    if (rule_id == "DUP-003" && isTRUE(system_clock_mapped)) {
      return("The second clock is declared unable to group readings into bins (time.system_time_anchors_bins: false), so this check was not run; DUP-002 used it.")
    }
    return(switch(
      rule_id,
      "DUP-002" = ,
      "DUP-003" = "Only one clock is mapped; map columns.system_time to the device system clock to run this two-clock check.",
      "Not executed."
    ))
  }
  order_note <- "Evaluated after exact copies, same-time conflicts, two-clock conflicts and out-of-range values were set aside (reference-detector order); detection only, no record was changed."
  base <- switch(
    rule_id,
    "TIME-003" = if (found) "Timestamps that decrease in source acquisition order were detected; start/end ordering and transmitter-clock direction were not testable." else "No timestamp decreased in source acquisition order; start/end ordering and transmitter-clock direction were not testable.",
    "DUP-002" = if (found) "Display-time bins mapped to several system-time bins were detected; the original value gives the system-time span of each group. Possible causes: the display clock was set back (end of daylight saving time, travel west, a manual correction), so displayed times repeat while the system clock runs on, or the same readings were stored again with a different system time, for example after an upload from another device. A span of about 1 hour suggests daylight saving, whole hours a time-zone change, and days a repeated upload." else "No display-time bin mapped to more than one system-time bin.",
    "DUP-003" = if (found) "System-time bins mapped to several display-time bins were detected; the original value gives the display-time span of each group. Possible causes: the same readings were stored with different display times because the device time or time zone was changed (travel, daylight saving, a manual correction), or because two display devices were set to different times. A span of about 1 hour suggests daylight saving, and whole hours a time-zone change." else "No system-time bin mapped to more than one display-time bin.",
    "TIME-004" = if (found) "Near-boundary readings were detected; the proposed corrected time is reported, not applied." else "No bin had readings spanning 297 to under 300 seconds.",
    "BIN-001" = if (found) "Bins holding more than one reading after the near-boundary shift were detected." else "No bin held more than one reading after the near-boundary shift.",
    "VALUE-005" = if (found) "Isolated Low or High codes were detected; they are retained and carried to sensitivity analysis." else "No isolated Low or High code was detected."
  )
  if (rule_id == "VALUE-005" && value005_not_assessed > 0) {
    base <- paste0(
      base, " ", value005_not_assessed,
      " participant(s) were not assessed because readings still shared a timestamp (timestamp_tie_policy: stop)."
    )
  }
  if (rule_id == "TIME-003") base else paste(base, order_note)
}

cgm_sequence_rule_coverage <- function(rule_id, executed, value005_not_assessed = 0) {
  if (!executed) return("not_executed")
  if (rule_id == "TIME-003") return("partial")
  if (rule_id == "VALUE-005" && value005_not_assessed > 0) return("partial")
  "full"
}
