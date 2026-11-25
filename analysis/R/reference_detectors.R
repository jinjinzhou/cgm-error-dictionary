# Reference detectors for dictionary entries, written from the definitions in
# analysis/config/cgm_quality_checklist.yaml (version 0.2.10). They count; they
# never change data. Input: a data.table with
#   patient_id, timestamp (POSIXct or seconds), glucose (numeric, NA if missing),
#   source_row (order in the source), and optionally system_time.
# Output: one row per entry with records flagged and participants affected.

suppressMessages(library(data.table))

reference_detectors <- function(data,
                                interval_minutes = 5,
                                low_code = 39, high_code = 401,
                                cap_low = 40, cap_high = 400,
                                window_minutes = 15, cap_distance = 60,
                                gap_minutes = 15, coverage_min_pct = 70,
                                near_boundary_seconds = 3,
                                system_anchor = TRUE, clock_limit_hours = 24) {
  # system_anchor = FALSE: the second clock cannot anchor a bin (for example a
  # transmitter counter that restarts), so DUP-003 is not checked and not used.
  d <- as.data.table(data)
  d[, t := as.numeric(timestamp)]
  two_clocks <- "system_time" %in% names(d)
  if (two_clocks) d[, s := as.numeric(system_time)] else d[, s := NA_real_]
  n_rows <- nrow(d); n_people <- uniqueN(d$patient_id)
  step <- interval_minutes * 60
  out <- list()
  add <- function(entry, what, records, people, note = "") {
    out[[length(out) + 1L]] <<- data.table(
      entry = entry, what = what, records = as.numeric(records),
      records_pct = round(100 * records / n_rows, 4),
      participants = as.numeric(people), participants_pct = round(100 * people / n_people, 2), note = note)
  }
  people_of <- function(flag) uniqueN(d$patient_id[flag])

  # Missing or unparseable timestamp; missing glucose
  add("TIME-001", "timestamp missing or unparseable", sum(is.na(d$t)), people_of(is.na(d$t)))
  add("VALUE-002", "glucose missing or not numeric", sum(is.na(d$glucose)), people_of(is.na(d$glucose)))

  # Rows out of time order within the source order
  setorder(d, patient_id, source_row)
  d[, back := !is.na(t) & !is.na(shift(t)) & t < shift(t), by = patient_id]
  add("TIME-003", "timestamp earlier than the row before it", sum(d$back), people_of(d$back))

  usable <- !is.na(d$t) & !is.na(d$glucose)
  # Exact duplicates: same patient, time(s), and glucose
  key <- if (two_clocks) c("patient_id", "t", "s", "glucose") else c("patient_id", "t", "glucose")
  d[, copy := FALSE]
  d[usable, copy := seq_len(.N) > 1L, by = key]
  add("DUP-001", "exact duplicate (copies beyond the first)", sum(d$copy), people_of(d$copy))

  # Different glucose at the same patient and time(s)
  key <- if (two_clocks) c("patient_id", "t", "s") else c("patient_id", "t")
  d[, conflict := FALSE]
  d[usable, conflict := uniqueN(glucose) > 1L, by = key]
  add("VALUE-001", "different glucose values at one timestamp", sum(d$conflict), people_of(d$conflict))

  # Two clocks that disagree, at the level of bins
  d[, clash_display := FALSE]; d[, clash_system := FALSE]
  if (two_clocks) {
    both <- usable & !is.na(d$s)
    d[, display_bin := floor(t / step)]; d[, system_bin := floor(s / step)]
    limit <- clock_limit_hours * 3600
    d[, near_display := FALSE]; d[, near_system := FALSE]
    d[both, c("clash_display", "near_display") := {
      clash <- uniqueN(system_bin) > 1L
      .(clash, clash && max(s) - min(s) <= limit)
    }, by = .(patient_id, display_bin)]
    note <- sprintf("%s rows lack a second clock", format(sum(usable & is.na(d$s)), big.mark = ","))
    add("DUP-002", "one display-time bin, several system-time bins", sum(d$clash_display), people_of(d$clash_display), note)
    add("DUP-002", sprintf("of these, system times within %d hours", clock_limit_hours), sum(d$near_display), people_of(d$near_display),
        "the limit used by the VHA pipeline; the dictionary sets none")
    if (system_anchor) {
      d[both, c("clash_system", "near_system") := {
        clash <- uniqueN(display_bin) > 1L
        .(clash, clash && max(t) - min(t) <= limit)
      }, by = .(patient_id, system_bin)]
      add("DUP-003", "one system-time bin, several display-time bins", sum(d$clash_system), people_of(d$clash_system), note)
      add("DUP-003", sprintf("of these, display times within %d hours", clock_limit_hours), sum(d$near_system), people_of(d$near_system),
          "the limit used by the VHA pipeline; the dictionary sets none")
    } else {
      add("DUP-003", "one system-time bin, several display-time bins", NA, NA, "not checked: second clock cannot anchor a bin")
    }
  } else {
    add("DUP-002", "one display-time bin, several system-time bins", NA, NA, "not checked: one clock only")
    add("DUP-003", "one system-time bin, several display-time bins", NA, NA, "not checked: one clock only")
  }

  # Codes and bounds
  low <- !is.na(d$glucose) & d$glucose == low_code; high <- !is.na(d$glucose) & d$glucose == high_code
  add("VALUE-003", "Low code", sum(low), people_of(low))
  add("VALUE-003", "High code", sum(high), people_of(high))
  share <- d[!is.na(glucose), .(high_pct = 100 * mean(glucose == high_code), low_pct = 100 * mean(glucose == low_code)), by = patient_id]
  add("VALUE-003", "participants with High codes above 5% of readings", NA, sum(share$high_pct > 5))
  out_of_bound <- !is.na(d$glucose) & (d$glucose < low_code | d$glucose > high_code)
  add("VALUE-004", "glucose outside the device's codes and range", sum(out_of_bound), people_of(out_of_bound))

  # Entries below are evaluated on rows left after the steps above
  r <- d[usable & !copy & !conflict & !clash_display & !clash_system & !out_of_bound]
  setorder(r, patient_id, t, source_row)
  r[, bin := floor(t / step)]
  r[, `:=`(n_bin = .N, span = max(t) - min(t), latest = t == max(t)), by = .(patient_id, bin)]
  near <- r$n_bin > 1L & r$span >= step - near_boundary_seconds & r$span < step & r$latest
  add("TIME-004", "latest reading of a bin whose readings span 297 to under 300 s", sum(near), uniqueN(r$patient_id[near]))
  r[, bin_after := bin + as.integer(near)]
  r[, n_after := .N, by = .(patient_id, bin_after)]
  add("BIN-001", "readings in a bin that still holds more than one", sum(r$n_after > 1L), uniqueN(r$patient_id[r$n_after > 1L]))

  # Isolated boundary values: no other reading within the window that lies near the cap
  isolated_count <- function(code, lower, upper) {
    candidates <- r[glucose == code, .(patient_id, t)]
    if (!nrow(candidates)) return(list(n = 0, people = 0, assessed = 0))
    support <- r[glucose >= lower & glucose <= upper, .(patient_id, t)]
    setkey(support, patient_id, t)
    window <- window_minutes * 60
    counted <- candidates[, {
      times <- support[.(.BY$patient_id), t, nomatch = NULL]
      .(t = t, near_cap = findInterval(t + window, times) - findInterval(t - window, times, left.open = TRUE) - 1L)  # minus the reading itself
    }, by = patient_id]
    list(n = sum(counted$near_cap <= 0), people = uniqueN(counted$patient_id[counted$near_cap <= 0]), assessed = nrow(candidates))
  }
  iso_low <- isolated_count(low_code, low_code, cap_low + cap_distance)
  iso_high <- isolated_count(high_code, cap_high - cap_distance, high_code)
  add("VALUE-005", "isolated Low code", iso_low$n, iso_low$people, sprintf("%s candidates", format(iso_low$assessed, big.mark = ",")))
  add("VALUE-005", "isolated High code", iso_high$n, iso_high$people, sprintf("%s candidates", format(iso_high$assessed, big.mark = ",")))

  # Gaps and coverage
  r[, gap := t - shift(t), by = patient_id]
  long_gap <- !is.na(r$gap) & r$gap > gap_minutes * 60
  add("COMPLETE-001", sprintf("gaps longer than %d minutes", gap_minutes), sum(long_gap), uniqueN(r$patient_id[long_gap]), "records = number of gaps")
  coverage <- r[, .(pct = 100 * uniqueN(bin) / (max(bin) - min(bin) + 1)), by = patient_id]
  add("COMPLETE-002", sprintf("participants with readings in under %d%% of the bins they span", coverage_min_pct),
      NA, sum(coverage$pct < coverage_min_pct), sprintf("median coverage %.1f%%", median(coverage$pct)))

  result <- rbindlist(out)
  attr(result, "rows") <- n_rows; attr(result, "participants") <- n_people
  result[]
}
