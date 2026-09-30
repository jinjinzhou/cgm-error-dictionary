hypoglycemia_event_metric_map <- function(config) {
  registry <- clinical_metric_registry(config)
  metric_ids <- c("hypo70_episodes", "hypo54_episodes")
  definitions <- lapply(metric_ids, function(metric_id) {
    metric <- clinical_metric_definition(registry, metric_id)
    definition_id <- metric$calculation$event_definition_id
    list(
      metric_id = metric_id,
      definition_id = definition_id,
      definition = clinical_event_definition(registry, definition_id)
    )
  })
  names(definitions) <- vapply(
    definitions,
    function(item) item$definition_id,
    character(1)
  )
  definitions
}

empty_governed_event_detail_table <- function() {
  base <- empty_hypoglycemia_event_table()
  data.frame(
    patient_id = character(),
    data_version = character(),
    event_definition_id = character(),
    event_metric_id = character(),
    event_estimand_id = character(),
    event_sequence = integer(),
    event_key = character(),
    metric_configuration_version = character(),
    project_version = character(),
    expected_interval_minutes = double(),
    maximum_gap_minutes = double(),
    count_policy = character(),
    processing_partition = character(),
    base,
    stringsAsFactors = FALSE
  )
}

patient_monitoring_profile <- function(data, episode_config) {
  expected_interval <- as.numeric(episode_config$expected_interval_minutes)
  maximum_gap <- as.numeric(episode_config$maximum_gap_minutes)
  split_data <- split(data, data$patient_id, drop = TRUE)
  dplyr::bind_rows(lapply(split_data, function(patient_data) {
    patient_data <- patient_data[order(patient_data$timestamp), , drop = FALSE]
    gaps <- as.numeric(diff(patient_data$timestamp), units = "mins")
    data.frame(
      patient_id = as.character(patient_data$patient_id[[1]]),
      n_records = nrow(patient_data),
      analysis_window_start = min(patient_data$timestamp),
      analysis_window_end = max(patient_data$timestamp) +
        as.difftime(expected_interval, units = "mins"),
      analysis_window_span_minutes = as.numeric(difftime(
        max(patient_data$timestamp) +
          as.difftime(expected_interval, units = "mins"),
        min(patient_data$timestamp),
        units = "mins"
      )),
      active_utc_days = length(unique(as.Date(
        patient_data$timestamp,
        tz = "UTC"
      ))),
      n_gap_boundaries = sum(gaps > maximum_gap),
      longest_observed_gap_minutes = if (length(gaps)) max(gaps) else 0,
      stringsAsFactors = FALSE
    )
  }))
}

summarise_patient_event_definition <- function(
    monitoring_profile,
    event_details,
    definition_id,
    metric_id,
    data_version,
    config,
    processing_partition) {
  event_rows <- event_details[
    event_details$event_definition_id == definition_id,
    ,
    drop = FALSE
  ]
  if (nrow(event_rows)) {
    event_rows$any_censored <-
      event_rows$left_censored | event_rows$right_censored
    event_rows$gap_censored <-
      event_rows$left_censor_reason == "gap" |
      event_rows$right_censor_reason == "gap"
    event_rows$gap_censored[is.na(event_rows$gap_censored)] <- FALSE
    event_rows$analysis_boundary_censored <-
      event_rows$left_censor_reason == "analysis_start" |
      event_rows$right_censor_reason == "analysis_end"
    event_rows$analysis_boundary_censored[
      is.na(event_rows$analysis_boundary_censored)
    ] <- FALSE
    counts <- event_rows |>
      dplyr::group_by(.data$patient_id) |>
      dplyr::summarise(
        event_count_primary = dplyr::n(),
        event_count_uncensored = sum(!.data$any_censored),
        event_count_any_censored = sum(.data$any_censored),
        event_count_left_censored = sum(.data$left_censored),
        event_count_right_censored = sum(.data$right_censored),
        event_count_gap_censored = sum(.data$gap_censored),
        event_count_analysis_boundary_censored = sum(
          .data$analysis_boundary_censored
        ),
        .groups = "drop"
      )
  } else {
    counts <- data.frame(
      patient_id = character(),
      event_count_primary = integer(),
      event_count_uncensored = integer(),
      event_count_any_censored = integer(),
      event_count_left_censored = integer(),
      event_count_right_censored = integer(),
      event_count_gap_censored = integer(),
      event_count_analysis_boundary_censored = integer(),
      stringsAsFactors = FALSE
    )
  }
  count_columns <- setdiff(names(counts), "patient_id")
  registry <- clinical_metric_registry(config)
  summary <- dplyr::left_join(monitoring_profile, counts, by = "patient_id")
  for (column in count_columns) {
    summary[[column]][is.na(summary[[column]])] <- 0L
    summary[[column]] <- as.integer(summary[[column]])
  }
  summary |>
    dplyr::mutate(
      data_version = data_version,
      event_definition_id = definition_id,
      event_metric_id = metric_id,
      event_estimand_id = "observed_sequence_event_count",
      metric_configuration_version = registry$clinical_metric_registry$version,
      project_version = config$project$version,
      expected_interval_minutes = as.numeric(
        config$analysis$episodes$expected_interval_minutes
      ),
      maximum_gap_minutes = as.numeric(
        config$analysis$episodes$maximum_gap_minutes
      ),
      count_policy = config$analysis$episodes$count_policy,
      sensitivity_count_policy =
        config$analysis$episodes$sensitivity_count_policy,
      event_count_difference_if_uncensored_only =
        .data$event_count_primary - .data$event_count_uncensored,
      participant_has_primary_event = .data$event_count_primary > 0L,
      participant_has_uncensored_event = .data$event_count_uncensored > 0L,
      processing_partition = processing_partition
    ) |>
    dplyr::select(dplyr::all_of(c(
      "patient_id",
      "data_version",
      "event_definition_id",
      "event_metric_id",
      "event_estimand_id",
      "n_records",
      "analysis_window_start",
      "analysis_window_end",
      "analysis_window_span_minutes",
      "active_utc_days",
      "n_gap_boundaries",
      "longest_observed_gap_minutes",
      "expected_interval_minutes",
      "maximum_gap_minutes",
      "event_count_primary",
      "event_count_uncensored",
      "event_count_any_censored",
      "event_count_left_censored",
      "event_count_right_censored",
      "event_count_gap_censored",
      "event_count_analysis_boundary_censored",
      "event_count_difference_if_uncensored_only",
      "participant_has_primary_event",
      "participant_has_uncensored_event",
      "count_policy",
      "sensitivity_count_policy",
      "metric_configuration_version",
      "project_version",
      "processing_partition"
    )))
}

validate_hypoglycemia_event_partition <- function(
    input_data,
    patient_summary,
    event_details,
    definition_map) {
  expected_summary_rows <-
    dplyr::n_distinct(input_data$patient_id) * length(definition_map)
  summary_key <- paste(
    patient_summary$patient_id,
    patient_summary$data_version,
    patient_summary$event_definition_id,
    sep = "\r"
  )
  detail_key <- paste(
    event_details$patient_id,
    event_details$data_version,
    event_details$event_definition_id,
    event_details$event_sequence,
    sep = "\r"
  )
  timing_valid <- if (!nrow(event_details)) {
    TRUE
  } else {
    start_to_confirm <- event_details$event_start <=
      event_details$onset_confirmed_at
    recovery_missing_consistent <-
      event_details$right_censored == is.na(event_details$event_end) &
      event_details$right_censored ==
        is.na(event_details$recovery_confirmed_at)
    recovered_order <- event_details$right_censored |
      (
        event_details$onset_confirmed_at <= event_details$event_end &
          event_details$event_end <= event_details$recovery_confirmed_at
      )
    all(start_to_confirm & recovery_missing_consistent & recovered_order)
  }
  count_reconciliation <- patient_summary |>
    dplyr::group_by(
      .data$data_version,
      .data$event_definition_id
    ) |>
    dplyr::summarise(
      summary_events = sum(.data$event_count_primary),
      .groups = "drop"
    )
  detail_reconciliation <- if (nrow(event_details)) {
    event_details |>
      dplyr::count(
        .data$data_version,
        .data$event_definition_id,
        name = "detail_events"
      )
  } else {
    count_reconciliation |>
      dplyr::transmute(
        .data$data_version,
        .data$event_definition_id,
        detail_events = 0L
      )
  }
  reconciliation <- dplyr::left_join(
    count_reconciliation,
    detail_reconciliation,
    by = c("data_version", "event_definition_id")
  )
  reconciliation$detail_events[is.na(reconciliation$detail_events)] <- 0L

  below70_id <- definition_map[["hypoglycemia_lt70_observed_sequence"]]$definition_id
  below54_id <- definition_map[["hypoglycemia_lt54_observed_sequence"]]$definition_id
  wide <- patient_summary |>
    dplyr::select(dplyr::all_of(c(
      "patient_id",
      "data_version",
      "event_definition_id",
      "event_count_primary",
      "event_count_uncensored"
    ))) |>
    tidyr::pivot_wider(
      names_from = "event_definition_id",
      values_from = c(
        "event_count_primary",
        "event_count_uncensored"
      )
    )
  primary70 <- paste0("event_count_primary_", below70_id)
  primary54 <- paste0("event_count_primary_", below54_id)
  level2_nested <- if (!nrow(event_details)) {
    TRUE
  } else {
    level1 <- event_details[
      event_details$event_definition_id == below70_id,
      ,
      drop = FALSE
    ]
    level2 <- event_details[
      event_details$event_definition_id == below54_id,
      ,
      drop = FALSE
    ]
    if (!nrow(level2)) {
      TRUE
    } else {
      level1_key <- paste(level1$patient_id, level1$data_version, sep = "\r")
      level2_key <- paste(level2$patient_id, level2$data_version, sep = "\r")
      all(vapply(seq_len(nrow(level2)), function(index) {
        candidates <- level1[level1_key == level2_key[[index]], , drop = FALSE]
        if (!nrow(candidates)) return(FALSE)
        candidate_end <- as.numeric(candidates$event_end)
        candidate_end[is.na(candidate_end)] <- Inf
        level2_start <- as.numeric(level2$event_start[[index]])
        any(
          as.numeric(candidates$event_start) <= level2_start &
            candidate_end >= level2_start
        )
      }, logical(1)))
    }
  }

  checks <- c(
    expected_patient_definition_rows =
      nrow(patient_summary) == expected_summary_rows,
    patient_summary_key_unique = !anyDuplicated(summary_key),
    event_detail_key_unique = !anyDuplicated(detail_key),
    event_timing_order_valid = timing_valid,
    primary_counts_reconcile_to_details = all(
      reconciliation$summary_events == reconciliation$detail_events
    ),
    uncensored_counts_do_not_exceed_primary = all(
      patient_summary$event_count_uncensored <=
        patient_summary$event_count_primary
    ),
    censored_plus_uncensored_reconciles = all(
      patient_summary$event_count_any_censored +
        patient_summary$event_count_uncensored ==
        patient_summary$event_count_primary
    ),
    # The hierarchy is required for the primary observed-sequence counts.
    # Definition-specific censor exclusion can legitimately reverse the
    # uncensored counts when a below-70 event begins at a boundary but its
    # nested below-54 sequence begins later inside the observed record.
    primary_below54_counts_do_not_exceed_below70 = all(
      wide[[primary54]] <= wide[[primary70]]
    ),
    below54_events_are_nested_within_below70 = level2_nested
  )
  if (!all(checks)) {
    failed <- names(checks)[!checks]
    stop(
      "Hypoglycemia-event partition validation failed: ",
      paste(failed, collapse = ", "),
      call. = FALSE
    )
  }
  checks
}

run_governed_hypoglycemia_events_data_frame <- function(
    data,
    config,
    data_version = "canonical",
    processing_partition = "in_memory") {
  required <- c("patient_id", "timestamp", "glucose_mg_dl")
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop(
      "Event analysis is missing required columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  if (!isTRUE(config$analysis$episodes$enabled_for_large_dataset)) {
    stop(
      "Dedicated large-dataset hypoglycemia-event analysis is disabled in configuration.",
      call. = FALSE
    )
  }
  if (!identical(
    config$analysis$episodes$sensitivity_count_policy,
    "exclude_any_boundary_censored"
  )) {
    stop(
      "Unsupported hypoglycemia-event sensitivity count policy.",
      call. = FALSE
    )
  }
  data <- data.frame(
    patient_id = as.character(data$patient_id),
    timestamp = as.POSIXct(data$timestamp, tz = "UTC"),
    glucose_mg_dl = suppressWarnings(as.numeric(data$glucose_mg_dl)),
    stringsAsFactors = FALSE
  )
  valid <- !is.na(data$patient_id) & nzchar(data$patient_id) &
    !is.na(data$timestamp) & is.finite(data$glucose_mg_dl)
  if (!all(valid)) {
    stop(
      "Dedicated event analysis requires complete patient, timestamp, and finite glucose values.",
      call. = FALSE
    )
  }
  if (anyDuplicated(data[c("patient_id", "timestamp")])) {
    stop(
      "Dedicated event analysis found duplicate patient timestamps.",
      call. = FALSE
    )
  }
  data <- data[order(data$patient_id, data$timestamp), , drop = FALSE]
  definition_map <- hypoglycemia_event_metric_map(config)
  monitoring <- patient_monitoring_profile(
    data,
    config$analysis$episodes
  )
  registry <- clinical_metric_registry(config)

  detail_rows <- list()
  detail_counter <- 0L
  split_data <- split(data, data$patient_id, drop = TRUE)
  for (patient_id in names(split_data)) {
    patient_data <- split_data[[patient_id]]
    for (definition_id in names(definition_map)) {
      definition_item <- definition_map[[definition_id]]
      events <- detect_governed_hypoglycemia_events(
        patient_data$timestamp,
        patient_data$glucose_mg_dl,
        definition_item$definition,
        config$analysis$episodes
      )
      if (!nrow(events)) next
      detail_counter <- detail_counter + 1L
      event_sequence <- as.integer(events$event_id)
      detail_rows[[detail_counter]] <- data.frame(
        patient_id = patient_id,
        data_version = data_version,
        event_definition_id = definition_id,
        event_metric_id = definition_item$metric_id,
        event_estimand_id = "observed_sequence_event_count",
        event_sequence = event_sequence,
        event_key = paste(
          patient_id,
          data_version,
          definition_id,
          sprintf("%06d", event_sequence),
          sep = "::"
        ),
        metric_configuration_version =
          registry$clinical_metric_registry$version,
        project_version = config$project$version,
        expected_interval_minutes = as.numeric(
          config$analysis$episodes$expected_interval_minutes
        ),
        maximum_gap_minutes = as.numeric(
          config$analysis$episodes$maximum_gap_minutes
        ),
        count_policy = config$analysis$episodes$count_policy,
        processing_partition = processing_partition,
        events,
        stringsAsFactors = FALSE
      )
    }
  }
  event_details <- if (length(detail_rows)) {
    dplyr::bind_rows(detail_rows)
  } else {
    empty_governed_event_detail_table()
  }
  patient_summary <- dplyr::bind_rows(lapply(
    names(definition_map),
    function(definition_id) {
      item <- definition_map[[definition_id]]
      summarise_patient_event_definition(
        monitoring,
        event_details,
        definition_id,
        item$metric_id,
        data_version,
        config,
        processing_partition
      )
    }
  ))
  checks <- validate_hypoglycemia_event_partition(
    data,
    patient_summary,
    event_details,
    definition_map
  )
  list(
    patient_summary = as.data.frame(patient_summary),
    event_details = as.data.frame(event_details),
    checks = checks
  )
}
