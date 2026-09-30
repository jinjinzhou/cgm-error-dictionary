# Descriptive diagnostics for selective CGM missingness (COMPLETE-003).
#
# The event is a gap after an observed reading, not an unobserved glucose state.
# These functions produce audit and sensitivity outputs; they do not establish
# why data are missing and do not alter source observations.

validate_complete003_parameters <- function(parameters) {
  required <- c(
    "interval_minutes",
    "gap_onset_minimum_missing_slots",
    "ordering",
    "terminal_interval_policy",
    "bin_collision_policy",
    "hour_clock",
    "minimum_stratum_transitions",
    "rate_of_change",
    "diagnostic_signal"
  )
  if (!is.list(parameters)) {
    stop("COMPLETE-003 parameters must be a named list.", call. = FALSE)
  }
  missing <- setdiff(required, names(parameters))
  if (length(missing)) {
    stop(
      "COMPLETE-003 parameters are missing: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  interval <- suppressWarnings(as.numeric(parameters$interval_minutes))
  minimum_missing <- suppressWarnings(as.integer(
    parameters$gap_onset_minimum_missing_slots
  ))
  minimum_stratum <- suppressWarnings(as.integer(
    parameters$minimum_stratum_transitions
  ))
  if (length(interval) != 1L || !is.finite(interval) || interval <= 0) {
    stop("COMPLETE-003 interval_minutes must be positive.", call. = FALSE)
  }
  if (length(minimum_missing) != 1L || is.na(minimum_missing) ||
      minimum_missing < 1L) {
    stop(
      "COMPLETE-003 gap_onset_minimum_missing_slots must be a positive integer.",
      call. = FALSE
    )
  }
  if (length(minimum_stratum) != 1L || is.na(minimum_stratum) ||
      minimum_stratum < 1L) {
    stop(
      "COMPLETE-003 minimum_stratum_transitions must be positive.",
      call. = FALSE
    )
  }
  scalar_contract <- list(
    ordering = "patient_then_canonical_utc_bin",
    terminal_interval_policy = "exclude_right_censored",
    bin_collision_policy = "stop",
    hour_clock = "UTC"
  )
  for (field in names(scalar_contract)) {
    observed <- as.character(parameters[[field]])
    if (!identical(observed, scalar_contract[[field]])) {
      stop(
        "The reference COMPLETE-003 implementation requires ",
        field,
        ": ",
        scalar_contract[[field]],
        ".",
        call. = FALSE
      )
    }
  }
  rate <- parameters$rate_of_change
  if (!is.list(rate) || !all(c(
    "require_immediately_preceding_bin",
    "stable_threshold_mg_dl_per_min",
    "rapid_threshold_mg_dl_per_min"
  ) %in% names(rate))) {
    stop("COMPLETE-003 rate_of_change parameters are incomplete.", call. = FALSE)
  }
  stable <- suppressWarnings(as.numeric(rate$stable_threshold_mg_dl_per_min))
  rapid <- suppressWarnings(as.numeric(rate$rapid_threshold_mg_dl_per_min))
  if (!isTRUE(rate$require_immediately_preceding_bin) ||
      length(stable) != 1L || length(rapid) != 1L ||
      !is.finite(stable) || !is.finite(rapid) ||
      stable <= 0 || rapid <= stable) {
    stop("COMPLETE-003 rate-of-change thresholds are invalid.", call. = FALSE)
  }
  signal <- parameters$diagnostic_signal
  signal_required <- c(
    "minimum_absolute_risk_difference_pp",
    "risk_ratio_lower",
    "risk_ratio_upper"
  )
  if (!is.list(signal) || !all(signal_required %in% names(signal))) {
    stop("COMPLETE-003 diagnostic_signal parameters are incomplete.", call. = FALSE)
  }
  minimum_difference <- suppressWarnings(as.numeric(
    signal$minimum_absolute_risk_difference_pp
  ))
  ratio_lower <- suppressWarnings(as.numeric(signal$risk_ratio_lower))
  ratio_upper <- suppressWarnings(as.numeric(signal$risk_ratio_upper))
  if (any(!is.finite(c(minimum_difference, ratio_lower, ratio_upper))) ||
      minimum_difference < 0 || ratio_lower <= 0 || ratio_lower >= 1 ||
      ratio_upper <= 1) {
    stop("COMPLETE-003 diagnostic-signal thresholds are invalid.", call. = FALSE)
  }
  invisible(list(
    interval_minutes = interval,
    gap_onset_minimum_missing_slots = minimum_missing,
    ordering = scalar_contract$ordering,
    terminal_interval_policy = scalar_contract$terminal_interval_policy,
    bin_collision_policy = scalar_contract$bin_collision_policy,
    hour_clock = scalar_contract$hour_clock,
    minimum_stratum_transitions = minimum_stratum,
    stable_threshold_mg_dl_per_min = stable,
    rapid_threshold_mg_dl_per_min = rapid,
    minimum_absolute_risk_difference_pp = minimum_difference,
    risk_ratio_lower = ratio_lower,
    risk_ratio_upper = ratio_upper
  ))
}

classify_preceding_glucose_range <- function(glucose, ranges) {
  dplyr::case_when(
    is.na(glucose) ~ NA_character_,
    glucose < ranges$very_low_upper_exclusive ~ "very_low_lt54",
    glucose < ranges$low_upper_exclusive ~ "low_54_to_lt70",
    glucose <= ranges$target_upper_inclusive ~ "target_70_to_180",
    glucose <= ranges$very_high_lower_exclusive ~ "high_gt180_to_250",
    TRUE ~ "very_high_gt250"
  )
}

classify_preceding_rate <- function(rate, stable_threshold, rapid_threshold) {
  dplyr::case_when(
    is.na(rate) ~ "not_estimable",
    rate <= -rapid_threshold ~ "rapid_fall",
    rate < -stable_threshold ~ "fall",
    rate <= stable_threshold ~ "stable",
    rate < rapid_threshold ~ "rise",
    TRUE ~ "rapid_rise"
  )
}

normalize_complete003_metadata <- function(values, missing_label) {
  normalized <- tolower(trimws(as.character(values)))
  normalized[is.na(normalized) | !nzchar(normalized)] <- missing_label
  normalized
}

classify_preceding_value_semantics <- function(
    glucose,
    censor_state,
    config) {
  low_mapping <- as.numeric(
    config$analysis$glucose$primary_censor_mapping$low
  )
  high_mapping <- as.numeric(
    config$analysis$glucose$primary_censor_mapping$high
  )
  very_low_upper <- as.numeric(
    config$analysis$ranges$very_low_upper_exclusive
  )
  dplyr::case_when(
    censor_state == "low" & glucose == low_mapping ~
      "low_censored_boundary",
    censor_state == "high" & glucose == high_mapping ~
      "high_censored_boundary",
    censor_state == "none" & glucose < very_low_upper ~
      "uncensored_numeric_lt54",
    censor_state == "none" ~ "uncensored_numeric_ge54",
    censor_state %in% c("low", "high") ~
      "censor_mapping_inconsistent",
    TRUE ~ "censor_metadata_unresolved"
  )
}

build_complete003_gap_transitions <- function(
    data,
    config,
    patient_col = "patient_id",
    timestamp_col = "timestamp",
    glucose_col = "glucose_mg_dl",
    device_col = NULL,
    glucose_state_col = NULL,
    source_timezone_col = NULL) {
  required_columns <- c(patient_col, timestamp_col, glucose_col)
  if (!is.null(device_col)) required_columns <- c(required_columns, device_col)
  if (!is.null(glucose_state_col)) {
    required_columns <- c(required_columns, glucose_state_col)
  }
  if (!is.null(source_timezone_col)) {
    required_columns <- c(required_columns, source_timezone_col)
  }
  assert_quality_columns(data, required_columns)
  normalized <- validate_complete003_parameters(
    config$analysis$complete003_selective_missingness
  )
  binning <- validate_binning_contract(config$analysis$binning)
  if (!identical(
    as.numeric(binning$interval_minutes),
    normalized$interval_minutes
  )) {
    stop(
      "COMPLETE-003 interval does not match the canonical binning contract.",
      call. = FALSE
    )
  }

  device <- if (is.null(device_col)) {
    rep("not_available", nrow(data))
  } else {
    normalize_complete003_metadata(data[[device_col]], "missing_device")
  }
  glucose_state <- if (is.null(glucose_state_col)) {
    rep("not_available", nrow(data))
  } else {
    normalize_complete003_metadata(
      data[[glucose_state_col]],
      "missing_censor_metadata"
    )
  }
  source_timezone <- if (is.null(source_timezone_col)) {
    rep("not_available", nrow(data))
  } else {
    normalize_complete003_metadata(
      data[[source_timezone_col]],
      "missing_source_timezone"
    )
  }
  working <- data.frame(
    source_row_index = seq_len(nrow(data)),
    patient_id = as.character(data[[patient_col]]),
    timestamp = as.POSIXct(data[[timestamp_col]], tz = "UTC"),
    glucose_mg_dl = suppressWarnings(as.numeric(data[[glucose_col]])),
    device = device,
    preceding_censor_state = glucose_state,
    source_timezone_label = source_timezone,
    stringsAsFactors = FALSE
  )
  valid_min <- as.numeric(config$analysis$glucose$valid_min)
  valid_max <- as.numeric(config$analysis$glucose$valid_max)
  working$usable <- !is.na(working$patient_id) &
    nzchar(working$patient_id) &
    !is.na(working$timestamp) &
    !is.na(working$glucose_mg_dl) &
    is.finite(working$glucose_mg_dl) &
    working$glucose_mg_dl >= valid_min &
    working$glucose_mg_dl <= valid_max
  usable <- working[working$usable, , drop = FALSE]
  usable$canonical_bin_start <- canonical_bin_start(
    usable$timestamp,
    config$analysis$binning
  )
  bin_collisions <- usable |>
    dplyr::count(.data$patient_id, .data$canonical_bin_start, name = "n") |>
    dplyr::filter(.data$n > 1L)
  if (nrow(bin_collisions)) {
    stop(
      paste(
        "COMPLETE-003 requires one usable reading per patient/canonical bin",
        "after prior duplicate and bin-collision handling."
      ),
      call. = FALSE
    )
  }
  ranges <- config$analysis$ranges
  transitions <- usable |>
    dplyr::arrange(.data$patient_id, .data$canonical_bin_start) |>
    dplyr::group_by(.data$patient_id) |>
    dplyr::mutate(
      previous_bin_start = dplyr::lag(.data$canonical_bin_start),
      previous_glucose_mg_dl = dplyr::lag(.data$glucose_mg_dl),
      next_timestamp = dplyr::lead(.data$timestamp),
      next_bin_start = dplyr::lead(.data$canonical_bin_start),
      bins_from_previous = as.numeric(difftime(
        .data$canonical_bin_start,
        .data$previous_bin_start,
        units = "mins"
      )) / normalized$interval_minutes,
      bins_to_next = as.numeric(difftime(
        .data$next_bin_start,
        .data$canonical_bin_start,
        units = "mins"
      )) / normalized$interval_minutes
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(.data$next_bin_start)) |>
    dplyr::mutate(
      bins_to_next = as.integer(round(.data$bins_to_next)),
      missing_expected_slots = pmax(.data$bins_to_next - 1L, 0L),
      gap_onset = .data$missing_expected_slots >=
        normalized$gap_onset_minimum_missing_slots,
      gap_duration_minutes = .data$missing_expected_slots *
        normalized$interval_minutes,
      elapsed_to_next_minutes = as.numeric(difftime(
        .data$next_timestamp,
        .data$timestamp,
        units = "mins"
      )),
      preceding_glucose_range = classify_preceding_glucose_range(
        .data$glucose_mg_dl,
        ranges
      ),
      preceding_value_semantics = classify_preceding_value_semantics(
        .data$glucose_mg_dl,
        .data$preceding_censor_state,
        config
      ),
      hour_utc = as.integer(format(
        .data$canonical_bin_start,
        "%H",
        tz = normalized$hour_clock
      )),
      time_period_utc = dplyr::case_when(
        .data$hour_utc < 6L ~ "00_05",
        .data$hour_utc < 12L ~ "06_11",
        .data$hour_utc < 18L ~ "12_17",
        TRUE ~ "18_23"
      ),
      preceding_rate_mg_dl_per_min = dplyr::if_else(
        !is.na(.data$bins_from_previous) &
          abs(.data$bins_from_previous - 1) < 1e-8,
        (.data$glucose_mg_dl - .data$previous_glucose_mg_dl) /
          normalized$interval_minutes,
        NA_real_
      ),
      preceding_rate_band = classify_preceding_rate(
        .data$preceding_rate_mg_dl_per_min,
        normalized$stable_threshold_mg_dl_per_min,
        normalized$rapid_threshold_mg_dl_per_min
      )
    ) |>
    dplyr::select(-"usable")

  if (nrow(transitions) && any(transitions$bins_to_next < 1L)) {
    stop("COMPLETE-003 produced a nonpositive ordered bin interval.", call. = FALSE)
  }
  list(
    transitions = as.data.frame(transitions, stringsAsFactors = FALSE),
    input_coverage = data.frame(
      input_records = nrow(data),
      usable_records = nrow(usable),
      unusable_records = nrow(data) - nrow(usable),
      eligible_transitions = nrow(transitions),
      terminal_observations_excluded = if (nrow(usable)) {
        dplyr::n_distinct(usable$patient_id)
      } else 0L,
      device_available = !is.null(device_col),
      glucose_state_available = !is.null(glucose_state_col),
      source_timezone_available = !is.null(source_timezone_col),
      stringsAsFactors = FALSE
    )
  )
}

summarise_complete003_gap_risk <- function(transitions, variable, parameters) {
  normalized <- validate_complete003_parameters(parameters)
  if (!variable %in% names(transitions)) {
    stop("Unknown COMPLETE-003 stratification variable: ", variable, call. = FALSE)
  }
  if (!nrow(transitions)) {
    return(data.frame(
      variable = character(), level = character(), eligible_transitions = integer(),
      participants = integer(), gap_onsets = integer(), missing_expected_slots = integer(),
      gap_onset_risk_pct = numeric(), risk_ci_lower_pct = numeric(),
      risk_ci_upper_pct = numeric(), overall_risk_pct = numeric(),
      risk_difference_vs_overall_pp = numeric(), risk_ratio_vs_overall = numeric(),
      patient_equal_weight_risk_pct = numeric(), mean_missing_slots_when_gap = numeric(),
      diagnostic_signal = logical(), stringsAsFactors = FALSE
    ))
  }
  working <- transitions
  working$.level <- as.character(working[[variable]])
  working$.level[is.na(working$.level) | !nzchar(working$.level)] <- "missing"
  by_patient <- working |>
    dplyr::group_by(.data$patient_id, .data$.level) |>
    dplyr::summarise(patient_risk = mean(.data$gap_onset), .groups = "drop") |>
    dplyr::group_by(.data$.level) |>
    dplyr::summarise(
      patient_equal_weight_risk_pct = 100 * mean(.data$patient_risk),
      .groups = "drop"
    )
  summary <- working |>
    dplyr::group_by(.data$.level) |>
    dplyr::summarise(
      eligible_transitions = dplyr::n(),
      participants = dplyr::n_distinct(.data$patient_id),
      gap_onsets = sum(.data$gap_onset),
      missing_expected_slots = sum(.data$missing_expected_slots),
      mean_missing_slots_when_gap = dplyr::if_else(
        .data$gap_onsets > 0L,
        .data$missing_expected_slots / .data$gap_onsets,
        NA_real_
      ),
      .groups = "drop"
    ) |>
    dplyr::left_join(by_patient, by = ".level")
  intervals <- t(vapply(seq_len(nrow(summary)), function(index) {
    100 * wilson_interval(
      summary$gap_onsets[[index]],
      summary$eligible_transitions[[index]]
    )
  }, numeric(2)))
  overall_risk <- 100 * mean(working$gap_onset)
  summary |>
    dplyr::mutate(
      variable = variable,
      level = .data$.level,
      gap_onset_risk_pct = 100 * .data$gap_onsets /
        .data$eligible_transitions,
      risk_ci_lower_pct = intervals[, 1],
      risk_ci_upper_pct = intervals[, 2],
      overall_risk_pct = overall_risk,
      risk_difference_vs_overall_pp = .data$gap_onset_risk_pct - overall_risk,
      risk_ratio_vs_overall = if (overall_risk > 0) {
        .data$gap_onset_risk_pct / overall_risk
      } else NA_real_,
      signal_eligible = .data$eligible_transitions >=
        normalized$minimum_stratum_transitions &
        !(.data$variable == "preceding_rate_band" &
          .data$level == "not_estimable") &
        !(.data$variable == "device" &
          .data$level %in% c("not_available", "missing_device")) &
        !(.data$variable == "preceding_censor_state" &
          .data$level %in% c(
            "not_available", "missing_censor_metadata", "ambiguous", "unknown"
          )) &
        !(.data$variable == "preceding_value_semantics" &
          .data$level %in% c(
            "censor_mapping_inconsistent", "censor_metadata_unresolved"
          )) &
        !(.data$variable == "source_timezone_label" &
          .data$level %in% c("not_available", "missing_source_timezone")),
      diagnostic_signal = .data$signal_eligible &
        abs(.data$risk_difference_vs_overall_pp) >=
          normalized$minimum_absolute_risk_difference_pp &
        (.data$risk_ratio_vs_overall <= normalized$risk_ratio_lower |
          .data$risk_ratio_vs_overall >= normalized$risk_ratio_upper)
    ) |>
    dplyr::select(dplyr::all_of(c(
      "variable", "level", "eligible_transitions", "participants",
      "gap_onsets", "missing_expected_slots", "gap_onset_risk_pct",
      "risk_ci_lower_pct", "risk_ci_upper_pct", "overall_risk_pct",
      "risk_difference_vs_overall_pp", "risk_ratio_vs_overall",
      "patient_equal_weight_risk_pct", "mean_missing_slots_when_gap",
      "signal_eligible", "diagnostic_signal"
    ))) |>
    as.data.frame(stringsAsFactors = FALSE)
}

run_complete003_selective_missingness_data_frame <- function(
    data,
    config,
    patient_col = "patient_id",
    timestamp_col = "timestamp",
    glucose_col = "glucose_mg_dl",
    device_col = NULL,
    glucose_state_col = NULL,
    source_timezone_col = NULL,
    retain_transitions = TRUE) {
  built <- build_complete003_gap_transitions(
    data,
    config,
    patient_col,
    timestamp_col,
    glucose_col,
    device_col,
    glucose_state_col,
    source_timezone_col
  )
  transitions <- built$transitions
  variables <- c(
    "preceding_glucose_range",
    "hour_utc",
    "time_period_utc",
    "preceding_rate_band"
  )
  if (!is.null(device_col)) variables <- c(variables, "device")
  if (!is.null(glucose_state_col)) {
    variables <- c(
      variables,
      "preceding_censor_state",
      "preceding_value_semantics"
    )
  }
  if (!is.null(source_timezone_col)) {
    variables <- c(variables, "source_timezone_label")
  }
  stratified <- dplyr::bind_rows(lapply(variables, function(variable) {
    summarise_complete003_gap_risk(
      transitions,
      variable,
      config$analysis$complete003_selective_missingness
    )
  }))
  participant_summary <- transitions |>
    dplyr::group_by(.data$patient_id) |>
    dplyr::summarise(
      eligible_transitions = dplyr::n(),
      gap_onsets = sum(.data$gap_onset),
      gap_onset_risk_pct = 100 * mean(.data$gap_onset),
      missing_expected_slots = sum(.data$missing_expected_slots),
      maximum_gap_duration_minutes = max(.data$gap_duration_minutes),
      .groups = "drop"
    ) |>
    as.data.frame(stringsAsFactors = FALSE)
  participant_stratum_risk <- dplyr::bind_rows(lapply(variables, function(variable) {
    working <- transitions
    working$level <- as.character(working[[variable]])
    working$level[is.na(working$level) | !nzchar(working$level)] <- "missing"
    working |>
      dplyr::group_by(.data$patient_id, .data$level) |>
      dplyr::summarise(
        eligible_transitions = dplyr::n(),
        gap_onsets = sum(.data$gap_onset),
        gap_onset_risk_pct = 100 * mean(.data$gap_onset),
        .groups = "drop"
      ) |>
      dplyr::mutate(variable = variable)
  })) |>
    dplyr::select(dplyr::all_of(c(
      "patient_id", "variable", "level", "eligible_transitions",
      "gap_onsets", "gap_onset_risk_pct"
    ))) |>
    as.data.frame(stringsAsFactors = FALSE)
  list(
    estimand = data.frame(
      unit = "eligible_observed_to_next_observed_transition",
      event = "one_or_more_missing_canonical_slots_before_next_observed_reading",
      terminal_interval_policy = "exclude_right_censored",
      interpretation = paste(
        "Descriptive diagnostic of whether observed gaps follow measured states;",
        "not a causal estimate and not evidence of glucose during a gap."
      ),
      stringsAsFactors = FALSE
    ),
    input_coverage = built$input_coverage,
    transitions = if (isTRUE(retain_transitions)) transitions else NULL,
    participant_summary = participant_summary,
    participant_stratum_risk = participant_stratum_risk,
    stratified_gap_rates = stratified,
    diagnostic_signals = stratified |>
      dplyr::filter(.data$diagnostic_signal) |>
      as.data.frame(stringsAsFactors = FALSE)
  )
}
