# Source-order and dual-clock diagnostics for CGM timestamp semantics.
#
# This module detects temporal contradictions without selecting a "true" clock
# or changing any timestamp. A one-hour discrepancy on a U.S. daylight-saving
# calendar date is reported as an association, not as proof of mechanism.

validate_time_semantics_parameters <- function(parameters) {
  required <- c(
    "source_ordering",
    "transmitter_comparison",
    "discrepancy_detection_tolerance_seconds",
    "exclusion_minimum_absolute_discrepancy_seconds",
    "one_hour_target_seconds",
    "one_hour_tolerance_seconds",
    "timestamp_tie_policy",
    "timestamp_repair_policy",
    "dst_interpretation"
  )
  if (!is.list(parameters)) {
    stop("Time-semantics parameters must be a named list.", call. = FALSE)
  }
  missing <- setdiff(required, names(parameters))
  if (length(missing)) {
    stop(
      "Time-semantics parameters are missing: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  scalar_contract <- list(
    source_ordering = "patient_source_file_source_record_index",
    transmitter_comparison = "successive_deltas_within_same_transmitter",
    timestamp_tie_policy = "exclude_affected_participant_intact",
    timestamp_repair_policy = "none",
    dst_interpretation = "calendar_association_only"
  )
  for (field in names(scalar_contract)) {
    if (!identical(as.character(parameters[[field]]), scalar_contract[[field]])) {
      stop(
        "The reference time-semantics implementation requires ",
        field,
        ": ",
        scalar_contract[[field]],
        ".",
        call. = FALSE
      )
    }
  }
  detection <- suppressWarnings(as.numeric(
    parameters$discrepancy_detection_tolerance_seconds
  ))
  exclusion <- suppressWarnings(as.numeric(
    parameters$exclusion_minimum_absolute_discrepancy_seconds
  ))
  one_hour <- suppressWarnings(as.numeric(parameters$one_hour_target_seconds))
  one_hour_tolerance <- suppressWarnings(as.numeric(
    parameters$one_hour_tolerance_seconds
  ))
  numeric_values <- c(detection, exclusion, one_hour, one_hour_tolerance)
  if (any(lengths(list(
    detection,
    exclusion,
    one_hour,
    one_hour_tolerance
  )) != 1L) || any(!is.finite(numeric_values)) ||
      detection < 0 || exclusion <= detection || one_hour <= exclusion ||
      one_hour_tolerance < 0) {
    stop("Time-semantics numeric thresholds are invalid.", call. = FALSE)
  }
  invisible(c(
    scalar_contract,
    list(
      discrepancy_detection_tolerance_seconds = detection,
      exclusion_minimum_absolute_discrepancy_seconds = exclusion,
      one_hour_target_seconds = one_hour,
      one_hour_tolerance_seconds = one_hour_tolerance
    )
  ))
}

is_us_spring_dst_calendar_date_utc <- function(timestamps) {
  utc_date <- as.Date(format(
    as.POSIXct(timestamps, tz = "UTC"),
    "%Y-%m-%d",
    tz = "UTC"
  ))
  day <- as.integer(format(utc_date, "%d"))
  month <- as.integer(format(utc_date, "%m"))
  weekday <- as.POSIXlt(utc_date, tz = "UTC")$wday
  !is.na(utc_date) & month == 3L & day >= 8L & day <= 14L & weekday == 0L
}

is_us_fall_dst_calendar_date_utc <- function(timestamps) {
  utc_date <- as.Date(format(
    as.POSIXct(timestamps, tz = "UTC"),
    "%Y-%m-%d",
    tz = "UTC"
  ))
  day <- as.integer(format(utc_date, "%d"))
  month <- as.integer(format(utc_date, "%m"))
  weekday <- as.POSIXlt(utc_date, tz = "UTC")$wday
  !is.na(utc_date) & month == 11L & day >= 1L & day <= 7L & weekday == 0L
}

audit_cgm_time_semantics_data_frame <- function(
    data,
    patient_col = "patient_id",
    timestamp_col = "timestamp",
    source_order_col = "source_record_index",
    glucose_col = NULL,
    transmitter_time_col = NULL,
    transmitter_id_col = NULL,
    source_timezone_col = NULL,
    stream_col = NULL,
    discrepancy_tolerance_seconds = 1,
    one_hour_tolerance_seconds = 1) {
  required <- c(patient_col, timestamp_col, source_order_col)
  optional <- c(
    glucose_col,
    transmitter_time_col,
    transmitter_id_col,
    source_timezone_col,
    stream_col
  )
  assert_quality_columns(data, c(required, optional[!is.null(optional)]))
  if (!is.numeric(discrepancy_tolerance_seconds) ||
      length(discrepancy_tolerance_seconds) != 1L ||
      !is.finite(discrepancy_tolerance_seconds) ||
      discrepancy_tolerance_seconds < 0) {
    stop("discrepancy_tolerance_seconds must be a nonnegative scalar.",
         call. = FALSE)
  }
  if (!is.numeric(one_hour_tolerance_seconds) ||
      length(one_hour_tolerance_seconds) != 1L ||
      !is.finite(one_hour_tolerance_seconds) ||
      one_hour_tolerance_seconds < 0) {
    stop("one_hour_tolerance_seconds must be a nonnegative scalar.",
         call. = FALSE)
  }

  missing_text <- function(values, label) {
    result <- as.character(values)
    result[is.na(result) | !nzchar(trimws(result))] <- label
    result
  }
  stream <- if (is.null(stream_col)) {
    rep("single_stream", nrow(data))
  } else missing_text(data[[stream_col]], "missing_stream")
  timezone <- if (is.null(source_timezone_col)) {
    rep("not_available", nrow(data))
  } else tolower(missing_text(
    data[[source_timezone_col]],
    "missing_source_timezone"
  ))
  transmitter_id <- if (is.null(transmitter_id_col)) {
    rep("not_available", nrow(data))
  } else missing_text(data[[transmitter_id_col]], "missing_transmitter")
  transmitter_time <- if (is.null(transmitter_time_col)) {
    rep(NA_real_, nrow(data))
  } else suppressWarnings(as.numeric(data[[transmitter_time_col]]))
  glucose <- if (is.null(glucose_col)) {
    rep(NA_real_, nrow(data))
  } else suppressWarnings(as.numeric(data[[glucose_col]]))

  working <- data.frame(
    source_row_index = seq_len(nrow(data)),
    patient_id = as.character(data[[patient_col]]),
    stream = stream,
    source_order = suppressWarnings(as.numeric(data[[source_order_col]])),
    timestamp = as.POSIXct(data[[timestamp_col]], tz = "UTC"),
    glucose_mg_dl = glucose,
    transmitter_time = transmitter_time,
    transmitter_id = transmitter_id,
    source_timezone_label = timezone,
    stringsAsFactors = FALSE
  )
  working$usable_order <- !is.na(working$patient_id) &
    nzchar(working$patient_id) &
    !is.na(working$stream) &
    nzchar(working$stream) &
    is.finite(working$source_order) &
    !is.na(working$timestamp)
  usable <- working[working$usable_order, , drop = FALSE]
  duplicate_order <- usable |>
    dplyr::count(
      .data$patient_id,
      .data$stream,
      .data$source_order,
      name = "records"
    ) |>
    dplyr::filter(.data$records > 1L)
  if (nrow(duplicate_order)) {
    stop(
      "Source acquisition order is not unique within patient and stream.",
      call. = FALSE
    )
  }

  transitions <- usable |>
    dplyr::arrange(
      .data$patient_id,
      .data$stream,
      .data$source_order,
      .data$source_row_index
    ) |>
    dplyr::group_by(.data$patient_id, .data$stream) |>
    dplyr::mutate(
      previous_source_order = dplyr::lag(.data$source_order),
      previous_timestamp = dplyr::lag(.data$timestamp),
      previous_transmitter_time = dplyr::lag(.data$transmitter_time),
      previous_transmitter_id = dplyr::lag(.data$transmitter_id),
      timestamp_delta_seconds = as.numeric(difftime(
        .data$timestamp,
        .data$previous_timestamp,
        units = "secs"
      )),
      transmitter_delta_seconds = .data$transmitter_time -
        .data$previous_transmitter_time,
      same_transmitter = .data$transmitter_id ==
        .data$previous_transmitter_id,
      transmitter_comparable = !is.na(.data$transmitter_delta_seconds) &
        .data$same_transmitter &
        .data$transmitter_id != "not_available" &
        .data$transmitter_id != "missing_transmitter",
      clock_delta_discrepancy_seconds = dplyr::if_else(
        .data$transmitter_comparable,
        .data$timestamp_delta_seconds - .data$transmitter_delta_seconds,
        NA_real_
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(.data$previous_timestamp)) |>
    dplyr::mutate(
      timestamp_reversal = .data$timestamp_delta_seconds < 0,
      forward_transmitter = .data$transmitter_comparable &
        .data$transmitter_delta_seconds > 0,
      reverse_with_forward_transmitter = .data$timestamp_reversal &
        .data$forward_transmitter,
      material_clock_discrepancy = .data$transmitter_comparable &
        abs(.data$clock_delta_discrepancy_seconds) >
          discrepancy_tolerance_seconds,
      one_hour_clock_discrepancy = .data$material_clock_discrepancy &
        abs(abs(.data$clock_delta_discrepancy_seconds) - 3600) <=
          one_hour_tolerance_seconds,
      us_spring_dst_calendar_date_utc =
        is_us_spring_dst_calendar_date_utc(.data$timestamp),
      us_fall_dst_calendar_date_utc =
        is_us_fall_dst_calendar_date_utc(.data$timestamp),
      spring_dst_associated_signature =
        .data$reverse_with_forward_transmitter &
        .data$one_hour_clock_discrepancy &
        .data$clock_delta_discrepancy_seconds < 0 &
        .data$us_spring_dst_calendar_date_utc,
      fall_dst_associated_signature =
        .data$forward_transmitter &
        !.data$timestamp_reversal &
        .data$one_hour_clock_discrepancy &
        .data$clock_delta_discrepancy_seconds > 0 &
        .data$us_fall_dst_calendar_date_utc,
      dst_associated_signature =
        .data$spring_dst_associated_signature |
        .data$fall_dst_associated_signature
    )

  timestamp_groups <- usable |>
    dplyr::group_by(.data$patient_id, .data$stream, .data$timestamp) |>
    dplyr::summarise(
      records = dplyr::n(),
      distinct_glucose_values = if (is.null(glucose_col)) {
        NA_integer_
      } else dplyr::n_distinct(.data$glucose_mg_dl),
      source_timezone_label = dplyr::first(.data$source_timezone_label),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$records > 1L) |>
    dplyr::mutate(
      timestamp_group_type = dplyr::case_when(
        is.na(.data$distinct_glucose_values) ~ "unclassified_tie",
        .data$distinct_glucose_values == 1L ~ "same_value_tie",
        TRUE ~ "different_value_tie"
      ),
      us_spring_dst_calendar_date_utc =
        is_us_spring_dst_calendar_date_utc(.data$timestamp)
    ) |>
    as.data.frame(stringsAsFactors = FALSE)

  participant_summary <- transitions |>
    dplyr::group_by(.data$patient_id) |>
    dplyr::summarise(
      ordered_transitions = dplyr::n(),
      timestamp_reversals = sum(.data$timestamp_reversal),
      reverse_with_forward_transmitter =
        sum(.data$reverse_with_forward_transmitter),
      material_clock_discrepancies =
        sum(.data$material_clock_discrepancy, na.rm = TRUE),
      one_hour_clock_discrepancies =
        sum(.data$one_hour_clock_discrepancy, na.rm = TRUE),
      spring_dst_associated_signatures =
        sum(.data$spring_dst_associated_signature, na.rm = TRUE),
      fall_dst_associated_signatures =
        sum(.data$fall_dst_associated_signature, na.rm = TRUE),
      dst_associated_signatures =
        sum(.data$dst_associated_signature, na.rm = TRUE),
      source_timezone_label = dplyr::first(.data$source_timezone_label),
      .groups = "drop"
    ) |>
    dplyr::left_join(
      timestamp_groups |>
        dplyr::group_by(.data$patient_id) |>
        dplyr::summarise(
          tied_timestamp_groups = dplyr::n(),
          same_value_ties = sum(
            .data$timestamp_group_type == "same_value_tie"
          ),
          different_value_ties = sum(
            .data$timestamp_group_type == "different_value_tie"
          ),
          .groups = "drop"
        ),
      by = "patient_id"
    ) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(c(
          "tied_timestamp_groups",
          "same_value_ties",
          "different_value_ties"
        )),
        ~ dplyr::coalesce(.x, 0L)
      ),
      affected = .data$timestamp_reversals > 0L |
        .data$material_clock_discrepancies > 0L |
        .data$tied_timestamp_groups > 0L
    ) |>
    as.data.frame(stringsAsFactors = FALSE)

  dataset_summary <- data.frame(
    input_records = nrow(data),
    usable_ordered_records = nrow(usable),
    unusable_ordered_records = nrow(data) - nrow(usable),
    participants = dplyr::n_distinct(usable$patient_id),
    ordered_transitions = nrow(transitions),
    transmitter_comparable_transitions = sum(
      transitions$transmitter_comparable
    ),
    timestamp_reversals = sum(transitions$timestamp_reversal),
    reverse_with_forward_transmitter = sum(
      transitions$reverse_with_forward_transmitter
    ),
    material_clock_discrepancies = sum(
      transitions$material_clock_discrepancy,
      na.rm = TRUE
    ),
    one_hour_clock_discrepancies = sum(
      transitions$one_hour_clock_discrepancy,
      na.rm = TRUE
    ),
    spring_dst_associated_signatures = sum(
      transitions$spring_dst_associated_signature,
      na.rm = TRUE
    ),
    fall_dst_associated_signatures = sum(
      transitions$fall_dst_associated_signature,
      na.rm = TRUE
    ),
    dst_associated_signatures = sum(
      transitions$dst_associated_signature,
      na.rm = TRUE
    ),
    tied_timestamp_groups = nrow(timestamp_groups),
    same_value_ties = sum(
      timestamp_groups$timestamp_group_type == "same_value_tie"
    ),
    different_value_ties = sum(
      timestamp_groups$timestamp_group_type == "different_value_tie"
    ),
    affected_participants = sum(participant_summary$affected),
    stringsAsFactors = FALSE
  )

  list(
    estimand = data.frame(
      ordering = "patient_stream_source_record_order",
      clock_comparison =
        "successive_timestamp_seconds_minus_successive_transmitter_seconds",
      dst_interpretation = paste(
        "Calendar association only; does not prove a daylight-saving",
        "mechanism or authorize timestamp repair."
      ),
      modifies = "none",
      stringsAsFactors = FALSE
    ),
    dataset_summary = dataset_summary,
    participant_summary = participant_summary,
    timestamp_groups = timestamp_groups,
    flagged_transitions = transitions |>
      dplyr::filter(
        .data$timestamp_reversal |
          .data$material_clock_discrepancy
      ) |>
      as.data.frame(stringsAsFactors = FALSE)
  )
}

load_validated_cgm_time_eligibility <- function(
    result_root,
    source_files,
    verify_source_md5 = TRUE) {
  if (!length(source_files) || any(!file.exists(source_files))) {
    stop("Time eligibility requires existing source Parquet files.",
         call. = FALSE)
  }
  result_root <- normalizePath(result_root, mustWork = TRUE)
  latest_path <- file.path(result_root, "latest_run.yaml")
  if (!file.exists(latest_path)) {
    stop("No validated time-provenance latest-run pointer was found.",
         call. = FALSE)
  }
  latest <- yaml::read_yaml(latest_path)
  output_directory <- normalizePath(
    latest$output_directory,
    mustWork = TRUE
  )
  manifest_path <- file.path(output_directory, "run_manifest.yaml")
  validation_path <- file.path(output_directory, "validation_summary.yaml")
  input_manifest_path <- file.path(output_directory, "input_file_manifest.csv")
  participant_path <- file.path(
    output_directory,
    "time_semantics_participant_summary.parquet"
  )
  required_paths <- c(
    manifest_path,
    validation_path,
    input_manifest_path,
    participant_path
  )
  if (any(!file.exists(required_paths))) {
    stop(
      "The validated time-provenance run is missing required artifacts: ",
      paste(basename(required_paths[!file.exists(required_paths)]),
            collapse = ", "),
      call. = FALSE
    )
  }
  manifest <- yaml::read_yaml(manifest_path)
  validation <- yaml::read_yaml(validation_path)
  if (!identical(manifest$status, "passed") ||
      !identical(validation$status, "passed")) {
    stop("The referenced time-provenance run did not pass validation.",
         call. = FALSE)
  }

  registered_inputs <- data.table::fread(input_manifest_path)
  current_inputs <- data.table::data.table(
    source_file = basename(source_files),
    size_bytes = as.numeric(file.info(source_files)$size)
  )
  if (isTRUE(verify_source_md5)) {
    current_inputs[, md5 := unname(tools::md5sum(source_files))]
  }
  data.table::setorder(registered_inputs, source_file)
  data.table::setorder(current_inputs, source_file)
  source_identity_matches <- identical(
    as.character(registered_inputs$source_file),
    as.character(current_inputs$source_file)
  ) && identical(
    as.numeric(registered_inputs$size_bytes),
    as.numeric(current_inputs$size_bytes)
  )
  if (isTRUE(verify_source_md5)) {
    source_identity_matches <- source_identity_matches && identical(
      as.character(registered_inputs$md5),
      as.character(current_inputs$md5)
    )
  }
  if (!source_identity_matches) {
    stop(
      "The current Parquet sources do not match the validated ",
      "time-provenance input manifest.",
      call. = FALSE
    )
  }

  participant_summary <- data.table::as.data.table(
    arrow::read_parquet(participant_path)
  )
  required_columns <- c("patient_id", "source_records", "time_ineligible")
  missing_columns <- setdiff(required_columns, names(participant_summary))
  if (length(missing_columns)) {
    stop(
      "The time-provenance participant summary is missing: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  if (anyDuplicated(participant_summary$patient_id) ||
      anyNA(participant_summary$patient_id) ||
      anyNA(participant_summary$time_ineligible)) {
    stop("The time-provenance participant eligibility is not unique or complete.",
         call. = FALSE)
  }
  source_participants <- nrow(participant_summary)
  source_records <- sum(participant_summary$source_records)
  ineligible <- participant_summary[time_ineligible == TRUE]
  eligible <- participant_summary[time_ineligible == FALSE]
  expected <- manifest$analytical_input
  if (!identical(as.numeric(source_participants),
                 as.numeric(expected$source_participants)) ||
      !identical(as.numeric(source_records),
                 as.numeric(expected$input_records)) ||
      !identical(as.numeric(nrow(ineligible)),
                 as.numeric(expected$time_anomaly_participants_excluded)) ||
      !identical(as.numeric(nrow(eligible)),
                 as.numeric(expected$time_eligible_participants)) ||
      !identical(as.numeric(sum(eligible$source_records)),
                 as.numeric(expected$time_eligible_records))) {
    stop("Time-provenance eligibility does not reconcile with its run manifest.",
         call. = FALSE)
  }

  list(
    run_id = manifest$run_id,
    output_directory = output_directory,
    manifest_path = manifest_path,
    manifest_md5 = unname(tools::md5sum(manifest_path)),
    ineligible_patient_ids = as.character(ineligible$patient_id),
    eligible_patient_ids = as.character(eligible$patient_id),
    participant_summary = participant_summary,
    aggregate_summary = data.frame(
      provenance_run_id = manifest$run_id,
      source_records = source_records,
      source_participants = source_participants,
      time_ineligible_records = sum(ineligible$source_records),
      time_ineligible_participants = nrow(ineligible),
      time_eligible_records = sum(eligible$source_records),
      time_eligible_participants = nrow(eligible),
      timestamp_repair_applied = FALSE,
      participant_exclusion_applied_intact = TRUE,
      stringsAsFactors = FALSE
    )
  )
}
