# Patient-level sensitivity analyses for probable CGM quality findings.
#
# These functions compare declared analytical policies. They do not infer the
# physiologically correct glucose value or modify a source dataset in place.

validate_value005_parameters <- function(parameters) {
  if (!is.list(parameters)) {
    stop("VALUE-005 parameters must be a named list.", call. = FALSE)
  }
  # Two neighbor definitions are supported.
  #   row_count   (checklist <= 0.2.9): the N adjacent rows on each side.
  #   time_window (checklist >= 0.2.10): every reading
  #               within a time window on each side; a neighbor supports the
  #               boundary value only if it is valid AND within cap_distance of
  #               the device cap (40 for the low code, 400 for the high code).
  neighbor_definition <- if (is.null(parameters$neighbor_definition)) {
    "row_count"
  } else {
    as.character(parameters$neighbor_definition)
  }
  if (!neighbor_definition %in% c("row_count", "time_window")) {
    stop(
      "VALUE-005 neighbor_definition must be row_count or time_window.",
      call. = FALSE
    )
  }
  required <- c(
    "boundary_values_mg_dl",
    "valid_neighbor_min_mg_dl",
    "valid_neighbor_max_mg_dl",
    "ordering",
    "timestamp_tie_policy",
    "primary_policy",
    "sensitivity_policy",
    if (neighbor_definition == "row_count") {
      "neighbor_count_each_side"
    } else {
      c(
        "neighbor_window_minutes_each_side",
        "cap_distance_mg_dl",
        "cap_reference_mg_dl"
      )
    }
  )
  missing <- setdiff(required, names(parameters))
  if (length(missing)) {
    stop(
      "VALUE-005 parameters are missing: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  boundaries <- suppressWarnings(as.numeric(unlist(
    parameters$boundary_values_mg_dl,
    use.names = FALSE
  )))
  valid_min <- suppressWarnings(as.numeric(parameters$valid_neighbor_min_mg_dl))
  valid_max <- suppressWarnings(as.numeric(parameters$valid_neighbor_max_mg_dl))
  boundaries <- sort(unique(boundaries))
  if (length(boundaries) != 2L || any(!is.finite(boundaries))) {
    stop(
      "VALUE-005 requires exactly two distinct finite boundary values.",
      call. = FALSE
    )
  }
  if (length(valid_min) != 1L || length(valid_max) != 1L ||
      !is.finite(valid_min) || !is.finite(valid_max) || valid_min > valid_max) {
    stop("VALUE-005 valid-neighbor range is invalid.", call. = FALSE)
  }
  if (!all(boundaries >= valid_min & boundaries <= valid_max)) {
    stop(
      "VALUE-005 boundary values must fall inside the valid-neighbor range.",
      call. = FALSE
    )
  }
  neighbor_count <- if (is.null(parameters$neighbor_count_each_side)) {
    NA_integer_
  } else {
    suppressWarnings(as.integer(parameters$neighbor_count_each_side))
  }
  if (neighbor_definition == "row_count" &&
      (length(neighbor_count) != 1L || is.na(neighbor_count) ||
        neighbor_count < 1L)) {
    stop(
      "VALUE-005 neighbor_count_each_side must be a positive integer.",
      call. = FALSE
    )
  }
  window_minutes <- NA_real_
  cap_distance <- NA_real_
  cap_low <- NA_real_
  cap_high <- NA_real_
  if (neighbor_definition == "time_window") {
    window_minutes <- suppressWarnings(as.numeric(
      parameters$neighbor_window_minutes_each_side
    ))
    cap_distance <- suppressWarnings(as.numeric(parameters$cap_distance_mg_dl))
    cap_reference <- parameters$cap_reference_mg_dl
    if (!is.list(cap_reference) ||
        is.null(cap_reference$low) || is.null(cap_reference$high)) {
      stop(
        "VALUE-005 cap_reference_mg_dl must list low and high cap values.",
        call. = FALSE
      )
    }
    cap_low <- suppressWarnings(as.numeric(cap_reference$low))
    cap_high <- suppressWarnings(as.numeric(cap_reference$high))
    if (length(window_minutes) != 1L || !is.finite(window_minutes) ||
        window_minutes <= 0) {
      stop(
        "VALUE-005 neighbor_window_minutes_each_side must be a positive number.",
        call. = FALSE
      )
    }
    if (length(cap_distance) != 1L || !is.finite(cap_distance) ||
        cap_distance < 0) {
      stop(
        "VALUE-005 cap_distance_mg_dl must be a non-negative number.",
        call. = FALSE
      )
    }
    if (length(cap_low) != 1L || length(cap_high) != 1L ||
        !is.finite(cap_low) || !is.finite(cap_high) || cap_low >= cap_high) {
      stop("VALUE-005 cap_reference_mg_dl values are invalid.", call. = FALSE)
    }
  }
  ordering <- as.character(parameters$ordering)
  if (!identical(ordering, "patient_then_timestamp")) {
    stop(
      "The reference VALUE-005 implementation requires ordering: patient_then_timestamp.",
      call. = FALSE
    )
  }
  tie_policy <- as.character(parameters$timestamp_tie_policy)
  if (!identical(tie_policy, "stop")) {
    stop(
      "The reference VALUE-005 implementation supports timestamp_tie_policy: stop only.",
      call. = FALSE
    )
  }
  primary_policy <- as.character(parameters$primary_policy)
  sensitivity_policy <- as.character(parameters$sensitivity_policy)
  if (!identical(primary_policy, "retain_isolated_boundary") ||
      !identical(sensitivity_policy, "exclude_isolated_boundary")) {
    stop(
      "VALUE-005 policies must declare retain versus exclude isolated boundary values.",
      call. = FALSE
    )
  }
  invisible(list(
    neighbor_definition = neighbor_definition,
    boundary_values_mg_dl = boundaries,
    neighbor_count_each_side = neighbor_count,
    neighbor_window_minutes_each_side = window_minutes,
    cap_distance_mg_dl = cap_distance,
    cap_reference_low_mg_dl = cap_low,
    cap_reference_high_mg_dl = cap_high,
    valid_neighbor_min_mg_dl = valid_min,
    valid_neighbor_max_mg_dl = valid_max,
    ordering = ordering,
    timestamp_tie_policy = tie_policy,
    primary_policy = primary_policy,
    sensitivity_policy = sensitivity_policy
  ))
}

empty_boundary_context <- function() {
  data.frame(
    rule_id = character(),
    source_row_index = integer(),
    patient_id = character(),
    timestamp = as.POSIXct(character(), tz = "UTC"),
    glucose_mg_dl = numeric(),
    boundary_type = character(),
    neighbor_definition = character(),
    preceding_positions_available = integer(),
    following_positions_available = integer(),
    valid_neighbor_count = integer(),
    supporting_neighbor_count = integer(),
    assessment_status = character(),
    is_isolated = logical(),
    stringsAsFactors = FALSE
  )
}

profile_boundary_value_context <- function(
    data,
    patient_col,
    timestamp_col,
    glucose_col,
    parameters) {
  assert_quality_columns(data, c(patient_col, timestamp_col, glucose_col))
  normalized <- validate_value005_parameters(parameters)
  working <- data.frame(
    .source_row_index = seq_len(nrow(data)),
    .patient_id = as.character(data[[patient_col]]),
    .timestamp = as.POSIXct(data[[timestamp_col]], tz = "UTC"),
    .glucose = suppressWarnings(as.numeric(data[[glucose_col]])),
    stringsAsFactors = FALSE
  )
  working$.is_candidate <- !is.na(working$.glucose) &
    working$.glucose %in% normalized$boundary_values_mg_dl
  if (!any(working$.is_candidate)) return(empty_boundary_context())

  assessable <- !is.na(working$.patient_id) & nzchar(working$.patient_id) &
    !is.na(working$.timestamp)
  ordered <- working[assessable, , drop = FALSE] |>
    dplyr::arrange(.data$.patient_id, .data$.timestamp, .data$.source_row_index)
  duplicate_keys <- ordered |>
    dplyr::count(.data$.patient_id, .data$.timestamp, name = "n") |>
    dplyr::filter(.data$n > 1L)
  if (nrow(duplicate_keys)) {
    stop(
      paste(
        "VALUE-005 requires unique patient/timestamp rows after prior",
        "duplicate and conflict handling; duplicate keys remain."
      ),
      call. = FALSE
    )
  }
  ordered$.is_valid_neighbor <- !is.na(ordered$.glucose) &
    is.finite(ordered$.glucose) &
    ordered$.glucose >= normalized$valid_neighbor_min_mg_dl &
    ordered$.glucose <= normalized$valid_neighbor_max_mg_dl
  low_boundary <- min(normalized$boundary_values_mg_dl)
  use_time_window <- identical(normalized$neighbor_definition, "time_window")
  window_seconds <- normalized$neighbor_window_minutes_each_side * 60

  profile_group <- function(group, patient_id) {
    candidate_positions <- which(group$.is_candidate)
    if (!length(candidate_positions)) return(empty_boundary_context())
    n <- nrow(group)
    times <- as.numeric(group$.timestamp)
    rows <- lapply(candidate_positions, function(position) {
      is_low <- group$.glucose[[position]] == low_boundary
      if (use_time_window) {
        # Every other reading of the same patient within the window.
        t0 <- times[[position]]
        lo <- findInterval(t0 - window_seconds, times, left.open = TRUE) + 1L
        hi <- findInterval(t0 + window_seconds, times)
        preceding <- if (lo <= position - 1L) seq.int(lo, position - 1L) else integer()
        following <- if (position + 1L <= hi) seq.int(position + 1L, hi) else integer()
        cap <- if (is_low) {
          normalized$cap_reference_low_mg_dl
        } else {
          normalized$cap_reference_high_mg_dl
        }
      } else {
        preceding <- seq.int(
          max(1L, position - normalized$neighbor_count_each_side),
          position - 1L
        )
        following <- seq.int(
          position + 1L,
          min(n, position + normalized$neighbor_count_each_side)
        )
        if (position == 1L) preceding <- integer()
        if (position == n) following <- integer()
        cap <- NA_real_
      }
      neighbor_positions <- c(preceding, following)
      valid_flags <- group$.is_valid_neighbor[neighbor_positions]
      valid_neighbor_count <- as.integer(sum(valid_flags))
      supporting_neighbor_count <- if (use_time_window) {
        as.integer(sum(
          valid_flags &
            abs(group$.glucose[neighbor_positions] - cap) <=
              normalized$cap_distance_mg_dl
        ))
      } else {
        valid_neighbor_count
      }
      data.frame(
        rule_id = "VALUE-005",
        source_row_index = group$.source_row_index[[position]],
        patient_id = patient_id,
        timestamp = group$.timestamp[[position]],
        glucose_mg_dl = group$.glucose[[position]],
        boundary_type = if (is_low) "low_boundary" else "high_boundary",
        neighbor_definition = normalized$neighbor_definition,
        preceding_positions_available = length(preceding),
        following_positions_available = length(following),
        valid_neighbor_count = valid_neighbor_count,
        supporting_neighbor_count = supporting_neighbor_count,
        assessment_status = "assessed",
        is_isolated = supporting_neighbor_count == 0L,
        stringsAsFactors = FALSE
      )
    })
    dplyr::bind_rows(rows)
  }
  assessed <- ordered |>
    dplyr::group_by(.data$.patient_id) |>
    dplyr::group_modify(function(.x, .y) {
      profile_group(.x, as.character(.y$.patient_id[[1]]))
    }) |>
    dplyr::ungroup() |>
    dplyr::select(-dplyr::any_of(".patient_id")) |>
    as.data.frame(stringsAsFactors = FALSE)

  unassessed_rows <- working$.is_candidate & !assessable
  unassessed <- if (any(unassessed_rows)) {
    data.frame(
      rule_id = "VALUE-005",
      source_row_index = working$.source_row_index[unassessed_rows],
      patient_id = working$.patient_id[unassessed_rows],
      timestamp = working$.timestamp[unassessed_rows],
      glucose_mg_dl = working$.glucose[unassessed_rows],
      boundary_type = ifelse(
        working$.glucose[unassessed_rows] == low_boundary,
        "low_boundary",
        "high_boundary"
      ),
      neighbor_definition = normalized$neighbor_definition,
      preceding_positions_available = NA_integer_,
      following_positions_available = NA_integer_,
      valid_neighbor_count = NA_integer_,
      supporting_neighbor_count = NA_integer_,
      assessment_status = "not_assessable_missing_patient_or_timestamp",
      is_isolated = NA,
      stringsAsFactors = FALSE
    )
  } else empty_boundary_context()

  dplyr::bind_rows(assessed, unassessed) |>
    dplyr::arrange(.data$source_row_index) |>
    as.data.frame(stringsAsFactors = FALSE)
}

detect_isolated_boundary_values <- function(
    data,
    patient_col,
    timestamp_col,
    glucose_col,
    parameters) {
  profile_boundary_value_context(
    data,
    patient_col,
    timestamp_col,
    glucose_col,
    parameters
  ) |>
    dplyr::filter(!is.na(.data$is_isolated), .data$is_isolated) |>
    as.data.frame(stringsAsFactors = FALSE)
}

neutral_threshold_crossing <- function(
    primary,
    sensitivity,
    threshold,
    target_type = c("minimum", "maximum")) {
  target_type <- match.arg(target_type)
  if (target_type == "minimum") {
    dplyr::case_when(
      is.na(primary) | is.na(sensitivity) ~ NA_character_,
      primary < threshold & sensitivity >= threshold ~ "below_to_meets_or_exceeds",
      primary >= threshold & sensitivity < threshold ~ "meets_or_exceeds_to_below",
      TRUE ~ "none"
    )
  } else {
    dplyr::case_when(
      is.na(primary) | is.na(sensitivity) ~ NA_character_,
      primary > threshold & sensitivity <= threshold ~ "above_to_meets_or_below",
      primary <= threshold & sensitivity > threshold ~ "meets_or_below_to_above",
      TRUE ~ "none"
    )
  }
}

compare_patient_metric_policies <- function(
    primary_metrics,
    sensitivity_metrics,
    primary_label = "retain_isolated_boundary",
    sensitivity_label = "exclude_isolated_boundary") {
  joined <- dplyr::full_join(
    primary_metrics |>
      dplyr::select(patient_id, dplyr::all_of(metric_column_names())),
    sensitivity_metrics |>
      dplyr::select(patient_id, dplyr::all_of(metric_column_names())),
    by = "patient_id",
    suffix = c("_primary", "_sensitivity")
  )
  metrics <- metric_column_names()
  metrics <- metrics[
    paste0(metrics, "_primary") %in% names(joined) &
      paste0(metrics, "_sensitivity") %in% names(joined)
  ]
  long <- dplyr::bind_rows(lapply(metrics, function(metric) {
    primary <- joined[[paste0(metric, "_primary")]]
    sensitivity <- joined[[paste0(metric, "_sensitivity")]]
    data.frame(
      patient_id = joined$patient_id,
      metric = metric,
      primary_policy = primary_label,
      sensitivity_policy = sensitivity_label,
      primary = primary,
      sensitivity = sensitivity,
      delta_sensitivity_minus_primary = sensitivity - primary,
      absolute_delta = abs(sensitivity - primary),
      relative_delta_pct = ifelse(
        !is.na(primary) & primary != 0,
        100 * (sensitivity - primary) / primary,
        NA_real_
      ),
      sensitivity_missing = !is.na(primary) & is.na(sensitivity),
      stringsAsFactors = FALSE
    )
  }))
  list(wide = joined, long = long)
}

derive_value005_policy_impact <- function(metric_wide, config) {
  thresholds <- config$clinical_impact
  registry <- clinical_metric_registry(config)
  target_ids <- thresholds$threshold_crossing_target_ids
  tir_target <- clinical_target_definition(registry, target_ids$tir_pct)
  cv_target <- clinical_target_definition(registry, target_ids$cv_pct)
  tbr70_target <- clinical_target_definition(registry, target_ids$tbr70_pct)
  tbr54_target <- clinical_target_definition(registry, target_ids$tbr54_pct)
  metric_wide |>
    dplyr::mutate(
      sensitivity_no_numeric_observations =
        !is.na(n_records_primary) & is.na(n_records_sensitivity),
      delta_tir_pp = tir_70_180_pct_sensitivity - tir_70_180_pct_primary,
      delta_tbr70_pp = tbr_70_pct_sensitivity - tbr_70_pct_primary,
      delta_tbr54_pp = tbr_54_pct_sensitivity - tbr_54_pct_primary,
      delta_tar180_pp = tar_180_pct_sensitivity - tar_180_pct_primary,
      delta_tar250_pp = tar_250_pct_sensitivity - tar_250_pct_primary,
      delta_cv_pp = cv_pct_sensitivity - cv_pct_primary,
      delta_gmi = gmi_sensitivity - gmi_primary,
      delta_mean_glucose_mg_dl =
        mean_glucose_sensitivity - mean_glucose_primary,
      tir_change_ge_1pp =
        abs(delta_tir_pp) >= thresholds$tir_absolute_change_pp[[1]],
      tir_change_ge_5pp =
        abs(delta_tir_pp) >= thresholds$tir_absolute_change_pp[[2]],
      tbr70_change_ge_0_5pp =
        abs(delta_tbr70_pp) >= thresholds$tbr70_absolute_change_pp[[1]],
      tbr70_change_ge_1pp =
        abs(delta_tbr70_pp) >= thresholds$tbr70_absolute_change_pp[[2]],
      tbr54_change_ge_0_25pp =
        abs(delta_tbr54_pp) >= thresholds$tbr54_absolute_change_pp[[1]],
      tbr54_change_ge_0_5pp =
        abs(delta_tbr54_pp) >= thresholds$tbr54_absolute_change_pp[[2]],
      gmi_change_ge_0_3 =
        abs(delta_gmi) >= thresholds$gmi_absolute_change[[1]],
      mean_glucose_change_ge_5 =
        abs(delta_mean_glucose_mg_dl) >=
        thresholds$mean_glucose_absolute_change_mg_dl[[1]],
      mean_glucose_change_ge_10 =
        abs(delta_mean_glucose_mg_dl) >=
        thresholds$mean_glucose_absolute_change_mg_dl[[2]],
      tir70_crossing = crossing_status_for_target(
        tir_70_180_pct_primary,
        tir_70_180_pct_sensitivity,
        tir_target
      ),
      cv36_crossing = crossing_status_for_target(
        cv_pct_primary,
        cv_pct_sensitivity,
        cv_target
      ),
      tbr70_target_crossing = crossing_status_for_target(
        tbr_70_pct_primary,
        tbr_70_pct_sensitivity,
        tbr70_target
      ),
      tbr54_target_crossing = crossing_status_for_target(
        tbr_54_pct_primary,
        tbr_54_pct_sensitivity,
        tbr54_target
      ),
      any_consensus_crossing =
        (!is.na(tir70_crossing) & tir70_crossing != "none") |
        (!is.na(cv36_crossing) & cv36_crossing != "none") |
        (!is.na(tbr70_target_crossing) &
          tbr70_target_crossing != "none") |
        (!is.na(tbr54_target_crossing) &
          tbr54_target_crossing != "none"),
      any_prespecified_large_change =
        (!is.na(tir_change_ge_5pp) & tir_change_ge_5pp) |
        (!is.na(tbr70_change_ge_1pp) & tbr70_change_ge_1pp) |
        (!is.na(tbr54_change_ge_0_5pp) & tbr54_change_ge_0_5pp) |
        (!is.na(gmi_change_ge_0_3) & gmi_change_ge_0_3) |
        (!is.na(mean_glucose_change_ge_10) & mean_glucose_change_ge_10)
    )
}

run_value005_sensitivity_data_frame <- function(
    data,
    config,
    patient_col = "patient_id",
    timestamp_col = "timestamp",
    glucose_col = "glucose_mg_dl",
    report_record_coverage = TRUE) {
  parameters <- config$analysis$value005_sensitivity
  normalized <- validate_value005_parameters(parameters)
  context <- profile_boundary_value_context(
    data,
    patient_col,
    timestamp_col,
    glucose_col,
    parameters
  )
  isolated <- context |>
    dplyr::filter(!is.na(.data$is_isolated), .data$is_isolated)

  canonical <- data.frame(
    source_row_index = seq_len(nrow(data)),
    patient_id = as.character(data[[patient_col]]),
    timestamp = as.POSIXct(data[[timestamp_col]], tz = "UTC"),
    glucose_mg_dl = suppressWarnings(as.numeric(data[[glucose_col]])),
    stringsAsFactors = FALSE
  )
  primary_data <- canonical |>
    dplyr::filter(
      !is.na(.data$patient_id),
      nzchar(.data$patient_id),
      !is.na(.data$timestamp),
      !is.na(.data$glucose_mg_dl),
      is.finite(.data$glucose_mg_dl),
      .data$glucose_mg_dl >= normalized$valid_neighbor_min_mg_dl,
      .data$glucose_mg_dl <= normalized$valid_neighbor_max_mg_dl
    )
  sensitivity_data <- primary_data |>
    dplyr::filter(!.data$source_row_index %in% isolated$source_row_index)
  include_episodes <- isTRUE(config$analysis$episodes$enabled_for_large_dataset)
  primary_metrics <- compute_patient_metrics_data_frame(
    primary_data,
    config,
    include_episodes = include_episodes
  )
  sensitivity_metrics <- compute_patient_metrics_data_frame(
    sensitivity_data,
    config,
    include_episodes = include_episodes
  )
  if (!isTRUE(report_record_coverage)) {
    primary_metrics$record_coverage_pct <- NA_real_
    sensitivity_metrics$record_coverage_pct <- NA_real_
  }
  comparison <- compare_patient_metric_policies(
    primary_metrics,
    sensitivity_metrics,
    normalized$primary_policy,
    normalized$sensitivity_policy
  )
  impact <- derive_value005_policy_impact(comparison$wide, config)
  per_patient <- context |>
    dplyr::filter(.data$assessment_status == "assessed") |>
    dplyr::group_by(.data$patient_id) |>
    dplyr::summarise(
      boundary_candidates = dplyr::n(),
      isolated_boundary_candidates = sum(.data$is_isolated),
      low_isolated_candidates = sum(
        .data$is_isolated & .data$boundary_type == "low_boundary"
      ),
      high_isolated_candidates = sum(
        .data$is_isolated & .data$boundary_type == "high_boundary"
      ),
      .groups = "drop"
    )
  prevalence <- data.frame(
    input_records = nrow(data),
    valid_primary_records = nrow(primary_data),
    boundary_candidates = nrow(context),
    assessed_boundary_candidates = sum(context$assessment_status == "assessed"),
    unassessed_boundary_candidates = sum(
      context$assessment_status != "assessed"
    ),
    isolated_boundary_candidates = nrow(isolated),
    affected_participants = dplyr::n_distinct(isolated$patient_id),
    low_isolated_candidates = sum(isolated$boundary_type == "low_boundary"),
    high_isolated_candidates = sum(isolated$boundary_type == "high_boundary"),
    isolated_per_1000_valid_records = if (nrow(primary_data)) {
      1000 * nrow(isolated) / nrow(primary_data)
    } else NA_real_,
    stringsAsFactors = FALSE
  )
  list(
    boundary_context = context,
    isolated_findings = as.data.frame(isolated, stringsAsFactors = FALSE),
    prevalence = prevalence,
    participant_burden = as.data.frame(per_patient, stringsAsFactors = FALSE),
    primary_metrics = primary_metrics,
    sensitivity_metrics = sensitivity_metrics,
    metric_changes = comparison$long,
    policy_impact = impact
  )
}
