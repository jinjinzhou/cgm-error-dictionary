# Governed clinical-metric definitions and cross-file consistency checks.
#
# The YAML registry is declarative. This file deliberately supports a small,
# typed set of calculations rather than evaluating arbitrary code from YAML.

read_clinical_metric_registry <- function(config) {
  registry_path <- resolve_config_path(
    config$project$clinical_metrics_path,
    config$.config_path,
    must_work = TRUE
  )
  registry <- yaml::read_yaml(registry_path)
  registry$.registry_path <- registry_path
  registry
}

clinical_metric_registry <- function(config) {
  registry <- config$.clinical_metric_registry
  if (is.null(registry)) {
    registry <- read_clinical_metric_registry(config)
    validate_clinical_metric_registry(registry)
  }
  registry
}

clinical_metric_definition <- function(registry, metric_id) {
  definition <- registry$metrics[[metric_id]]
  if (is.null(definition)) {
    stop("Unknown clinical metric: ", metric_id, call. = FALSE)
  }
  definition
}

clinical_target_definition <- function(registry, target_id) {
  definition <- registry$clinical_targets[[target_id]]
  if (is.null(definition)) {
    stop("Unknown clinical target: ", target_id, call. = FALSE)
  }
  definition
}

clinical_event_definition <- function(registry, event_definition_id) {
  definition <- registry$event_definitions[[event_definition_id]]
  if (is.null(definition)) {
    stop(
      "Unknown clinical event definition: ",
      event_definition_id,
      call. = FALSE
    )
  }
  definition
}

metric_registry_output_fields <- function(registry, contract_only = TRUE) {
  metric_ids <- names(registry$metrics)
  if (isTRUE(contract_only)) {
    metric_ids <- metric_ids[vapply(
      registry$metrics[metric_ids],
      function(metric) isTRUE(metric$contract_metric),
      logical(1)
    )]
  }
  unname(vapply(
    registry$metrics[metric_ids],
    `[[`,
    character(1),
    "output_field"
  ))
}

validate_clinical_metric_registry <- function(registry) {
  required_top <- c(
    "clinical_metric_registry", "estimands", "event_definitions",
    "population_profiles",
    "metrics", "clinical_targets", "project_change_thresholds"
  )
  missing_top <- setdiff(required_top, names(registry))
  if (length(missing_top)) {
    stop(
      "Clinical-metric registry is missing: ",
      paste(missing_top, collapse = ", "),
      call. = FALSE
    )
  }

  metadata <- registry$clinical_metric_registry
  required_metadata <- c(
    "id", "version", "primary_population_profile_id",
    "primary_estimand_id", "source_ids", "claim_boundary"
  )
  missing_metadata <- setdiff(required_metadata, names(metadata))
  if (length(missing_metadata)) {
    stop(
      "Clinical-metric registry metadata is missing: ",
      paste(missing_metadata, collapse = ", "),
      call. = FALSE
    )
  }
  if (!identical(metadata$id, "cgm-clinical-metric-registry")) {
    stop("Clinical-metric registry ID is invalid.", call. = FALSE)
  }
  if (is.null(registry$estimands[[metadata$primary_estimand_id]])) {
    stop("Primary metric estimand does not resolve.", call. = FALSE)
  }
  if (is.null(registry$population_profiles[[
    metadata$primary_population_profile_id
  ]])) {
    stop("Primary clinical population profile does not resolve.", call. = FALSE)
  }

  metric_ids <- names(registry$metrics)
  estimand_ids <- names(registry$estimands)
  event_definition_ids <- names(registry$event_definitions)
  population_ids <- names(registry$population_profiles)
  if (!length(metric_ids) || any(!nzchar(metric_ids))) {
    stop("Clinical-metric registry must contain named metrics.", call. = FALSE)
  }
  required_metric_fields <- c(
    "label", "output_field", "contract_metric", "classification", "unit",
    "input_fields", "calculation", "denominator", "estimand_ids",
    "population_profile_ids", "source_ids", "limitations"
  )
  allowed_calculation_types <- c(
    "count_finite", "distinct_utc_calendar_dates",
    "expected_reading_count_ratio", "arithmetic_mean", "median",
    "estimand_specific_standard_deviation", "coefficient_of_variation",
    "linear_transform_of_mean_glucose", "range_proportion",
    "governed_event_count"
  )

  required_event_fields <- c(
    "label", "classification", "source_ids",
    "expected_interval_minutes_from", "maximum_gap_minutes_from",
    "onset", "recovery", "gaps", "duplicate_timestamp_policy",
    "count_policy", "nesting", "claim_boundary"
  )
  if (!length(event_definition_ids) || any(!nzchar(event_definition_ids))) {
    stop(
      "Clinical-metric registry must contain named event definitions.",
      call. = FALSE
    )
  }
  for (event_definition_id in event_definition_ids) {
    definition <- registry$event_definitions[[event_definition_id]]
    missing_fields <- setdiff(required_event_fields, names(definition))
    if (length(missing_fields)) {
      stop(
        "Clinical event definition ", event_definition_id, " is missing: ",
        paste(missing_fields, collapse = ", "),
        call. = FALSE
      )
    }
    if (!identical(
      definition$classification,
      "consensus_definition_with_project_operationalization"
    )) {
      stop(
        "Clinical event definition ", event_definition_id,
        " has an invalid classification.",
        call. = FALSE
      )
    }
    if (!identical(definition$onset$comparator, "lt") ||
        !identical(definition$recovery$comparator, "ge") ||
        !identical(
          definition$onset$duration_support,
          "bounded_expected_sampling_interval_support"
        ) ||
        !identical(
          definition$recovery$event_end,
          "first_reading_of_confirmed_recovery_run"
        ) ||
        !identical(definition$gaps$interpolation, "none") ||
        !identical(definition$duplicate_timestamp_policy, "stop") ||
        !identical(
          definition$count_policy,
          "qualifying_onsets_including_boundary_censored"
        )) {
      stop(
        "Clinical event definition ", event_definition_id,
        " has unsupported operational semantics.",
        call. = FALSE
      )
    }
    numeric_parameters <- c(
      suppressWarnings(as.numeric(definition$onset$threshold_mg_dl)),
      suppressWarnings(as.numeric(definition$onset$minimum_duration_minutes)),
      suppressWarnings(as.numeric(definition$recovery$threshold_mg_dl)),
      suppressWarnings(as.numeric(definition$recovery$minimum_duration_minutes))
    )
    if (length(numeric_parameters) != 4L ||
        any(!is.finite(numeric_parameters)) ||
        any(numeric_parameters[c(2L, 4L)] <= 0)) {
      stop(
        "Clinical event definition ", event_definition_id,
        " has invalid numeric parameters.",
        call. = FALSE
      )
    }
  }

  output_fields <- character()
  for (metric_id in metric_ids) {
    metric <- registry$metrics[[metric_id]]
    missing_fields <- setdiff(required_metric_fields, names(metric))
    if (length(missing_fields)) {
      stop(
        "Clinical metric ", metric_id, " is missing: ",
        paste(missing_fields, collapse = ", "),
        call. = FALSE
      )
    }
    if (!identical(metric$output_field, metric_id)) {
      stop(
        "Clinical metric ", metric_id,
        " must use the same stable output_field.",
        call. = FALSE
      )
    }
    output_fields <- c(output_fields, metric$output_field)
    unknown_estimands <- setdiff(
      unlist(metric$estimand_ids, use.names = FALSE),
      estimand_ids
    )
    unknown_populations <- setdiff(
      unlist(metric$population_profile_ids, use.names = FALSE),
      population_ids
    )
    if (length(unknown_estimands)) {
      stop(
        "Clinical metric ", metric_id, " references unknown estimands: ",
        paste(unknown_estimands, collapse = ", "),
        call. = FALSE
      )
    }
    if (length(unknown_populations)) {
      stop(
        "Clinical metric ", metric_id,
        " references unknown population profiles: ",
        paste(unknown_populations, collapse = ", "),
        call. = FALSE
      )
    }
    calculation_type <- as.character(metric$calculation$type)
    if (length(calculation_type) != 1L ||
        !calculation_type %in% allowed_calculation_types) {
      stop(
        "Clinical metric ", metric_id,
        " uses an unsupported calculation type.",
        call. = FALSE
      )
    }
    if (identical(calculation_type, "range_proportion")) {
      lower <- suppressWarnings(as.numeric(metric$calculation$lower_mg_dl))
      upper <- suppressWarnings(as.numeric(metric$calculation$upper_mg_dl))
      if (!length(lower)) lower <- -Inf
      if (!length(upper)) upper <- Inf
      if (length(lower) != 1L || length(upper) != 1L ||
          is.na(lower) || is.na(upper) || lower >= upper) {
        stop("Clinical metric ", metric_id, " has invalid range bounds.", call. = FALSE)
      }
      if (is.finite(lower) && is.null(metric$calculation$lower_boundary)) {
        stop("Clinical metric ", metric_id, " lacks lower-boundary semantics.", call. = FALSE)
      }
      if (is.finite(upper) && is.null(metric$calculation$upper_boundary)) {
        stop("Clinical metric ", metric_id, " lacks upper-boundary semantics.", call. = FALSE)
      }
    }
    if (identical(calculation_type, "governed_event_count")) {
      event_definition_id <- as.character(
        metric$calculation$event_definition_id
      )
      if (length(event_definition_id) != 1L ||
          !event_definition_id %in% event_definition_ids) {
        stop(
          "Clinical metric ", metric_id,
          " references an unknown event definition.",
          call. = FALSE
        )
      }
      if (!"observed_sequence_event_count" %in% metric$estimand_ids) {
        stop(
          "Clinical metric ", metric_id,
          " must use the observed-sequence event estimand.",
          call. = FALSE
        )
      }
    }
  }
  if (anyDuplicated(output_fields)) {
    stop("Clinical metric output fields must be unique.", call. = FALSE)
  }

  allowed_comparators <- c("lt", "le", "gt", "ge")
  for (target_id in names(registry$clinical_targets)) {
    target <- registry$clinical_targets[[target_id]]
    required_target <- c(
      "metric_id", "population_profile_id", "comparator", "threshold",
      "unit", "target_type", "source_ids"
    )
    missing_target <- setdiff(required_target, names(target))
    if (length(missing_target)) {
      stop(
        "Clinical target ", target_id, " is missing: ",
        paste(missing_target, collapse = ", "),
        call. = FALSE
      )
    }
    if (!target$metric_id %in% metric_ids) {
      stop("Clinical target ", target_id, " references an unknown metric.", call. = FALSE)
    }
    if (!target$population_profile_id %in% population_ids) {
      stop("Clinical target ", target_id, " references an unknown population.", call. = FALSE)
    }
    if (!target$comparator %in% allowed_comparators) {
      stop("Clinical target ", target_id, " uses an unknown comparator.", call. = FALSE)
    }
    threshold <- suppressWarnings(as.numeric(target$threshold))
    if (length(threshold) != 1L || !is.finite(threshold)) {
      stop("Clinical target ", target_id, " has an invalid threshold.", call. = FALSE)
    }
    if (!identical(target$unit, registry$metrics[[target$metric_id]]$unit)) {
      stop("Clinical target ", target_id, " has a metric-unit mismatch.", call. = FALSE)
    }
  }

  for (threshold_id in names(registry$project_change_thresholds)) {
    threshold <- registry$project_change_thresholds[[threshold_id]]
    if (!threshold$metric_id %in% metric_ids) {
      stop(
        "Project change threshold ", threshold_id,
        " references an unknown metric.",
        call. = FALSE
      )
    }
    values <- suppressWarnings(as.numeric(unlist(
      threshold$values,
      use.names = FALSE
    )))
    if (!length(values) || any(!is.finite(values)) || any(values <= 0)) {
      stop("Project change threshold ", threshold_id, " is invalid.", call. = FALSE)
    }
    if (!identical(threshold$threshold_type, "project_prespecified_descriptive") ||
        !identical(threshold$universal_mcid, FALSE)) {
      stop(
        "Project change threshold ", threshold_id,
        " must be labeled as prespecified and not a universal MCID.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

metric_registry_parameters <- function(config) {
  registry <- clinical_metric_registry(config)
  range_calculation <- function(metric_id) {
    clinical_metric_definition(registry, metric_id)$calculation
  }
  gmi <- clinical_metric_definition(registry, "gmi")$calculation
  list(
    registry_id = registry$clinical_metric_registry$id,
    registry_version = as.character(registry$clinical_metric_registry$version),
    primary_estimand_id = registry$clinical_metric_registry$primary_estimand_id,
    primary_population_profile_id =
      registry$clinical_metric_registry$primary_population_profile_id,
    ranges = list(
      very_low_upper_exclusive = range_calculation("tbr_54_pct")$upper_mg_dl,
      low_upper_exclusive = range_calculation("tbr_70_pct")$upper_mg_dl,
      tight_lower_inclusive = range_calculation("titr_70_140_pct")$lower_mg_dl,
      tight_upper_inclusive = range_calculation("titr_70_140_pct")$upper_mg_dl,
      target_lower_inclusive = range_calculation("tir_70_180_pct")$lower_mg_dl,
      target_upper_inclusive = range_calculation("tir_70_180_pct")$upper_mg_dl,
      high_lower_exclusive = range_calculation("tar_180_pct")$lower_mg_dl,
      very_high_lower_exclusive = range_calculation("tar_250_pct")$lower_mg_dl
    ),
    gmi_intercept = as.numeric(gmi$intercept),
    gmi_slope = as.numeric(gmi$slope)
  )
}

target_achieved <- function(value, comparator, threshold) {
  threshold <- as.numeric(threshold)
  result <- switch(
    comparator,
    lt = value < threshold,
    le = value <= threshold,
    gt = value > threshold,
    ge = value >= threshold,
    stop("Unsupported clinical-target comparator: ", comparator, call. = FALSE)
  )
  result[is.na(value)] <- NA
  result
}

crossing_status_for_target <- function(raw, cleaned, target) {
  raw_achieved <- target_achieved(raw, target$comparator, target$threshold)
  cleaned_achieved <- target_achieved(
    cleaned,
    target$comparator,
    target$threshold
  )
  status <- rep(NA_character_, length(raw_achieved))
  complete <- !is.na(raw_achieved) & !is.na(cleaned_achieved)
  status[complete & !raw_achieved & cleaned_achieved] <- "improved"
  status[complete & raw_achieved & !cleaned_achieved] <- "worsened"
  status[complete & raw_achieved == cleaned_achieved] <- "none"
  status
}

validate_clinical_metric_alignment <- function(registry, config, contract) {
  validate_clinical_metric_registry(registry)
  parameters <- metric_registry_parameters(config)
  configured_ranges <- config$analysis$ranges
  for (field in names(parameters$ranges)) {
    if (!identical(
      as.numeric(configured_ranges[[field]]),
      as.numeric(parameters$ranges[[field]])
    )) {
      stop(
        "Analysis range ", field,
        " does not match the clinical-metric registry.",
        call. = FALSE
      )
    }
  }

  episode_config <- config$analysis$episodes
  if (!identical(
    episode_config$definition_family,
    "consensus_observed_sequence_v1"
  ) || !identical(
    episode_config$level_2_nesting_policy,
    "subset_of_below_70_events"
  )) {
    stop("Episode definition family or nesting policy is invalid.", call. = FALSE)
  }
  expected_episode_config <- list(
    expected_interval_minutes_from = "expected_interval_minutes",
    maximum_gap_minutes_from = "maximum_gap_minutes"
  )
  for (event_definition_id in names(registry$event_definitions)) {
    definition <- registry$event_definitions[[event_definition_id]]
    if (!identical(
      as.numeric(episode_config$expected_interval_minutes),
      as.numeric(config$analysis$window$interval_minutes)
    )) {
      stop(
        "Episode expected interval must match the analysis-window interval.",
        call. = FALSE
      )
    }
    if (!identical(
      as.numeric(definition$onset$minimum_duration_minutes),
      as.numeric(episode_config$minimum_event_duration_minutes)
    ) || !identical(
      as.numeric(definition$recovery$minimum_duration_minutes),
      as.numeric(episode_config$minimum_recovery_duration_minutes)
    ) || !identical(
      as.numeric(definition$recovery$threshold_mg_dl),
      as.numeric(episode_config$recovery_threshold_mg_dl)
    ) || !identical(
      definition$onset$duration_support,
      episode_config$duration_support
    ) || !identical(definition$gaps$policy, episode_config$gap_policy) ||
        !identical(definition$gaps$interpolation, episode_config$interpolation) ||
        !identical(
          definition$duplicate_timestamp_policy,
          episode_config$duplicate_timestamp_policy
        ) || !identical(definition$count_policy, episode_config$count_policy)) {
      stop(
        "Episode configuration differs from clinical event definition ",
        event_definition_id, ".",
        call. = FALSE
      )
    }
    for (field in names(expected_episode_config)) {
      expected_path <- paste0(
        "analysis.episodes.",
        expected_episode_config[[field]]
      )
      if (!identical(definition[[field]], expected_path)) {
        stop(
          "Clinical event definition ", event_definition_id,
          " has a mismatched configuration reference.",
          call. = FALSE
        )
      }
    }
  }
  expected_event_thresholds <- c(
    hypoglycemia_lt70_observed_sequence =
      as.numeric(config$analysis$ranges$low_upper_exclusive),
    hypoglycemia_lt54_observed_sequence =
      as.numeric(config$analysis$ranges$very_low_upper_exclusive)
  )
  for (event_definition_id in names(expected_event_thresholds)) {
    definition <- clinical_event_definition(registry, event_definition_id)
    if (!identical(
      as.numeric(definition$onset$threshold_mg_dl),
      unname(expected_event_thresholds[[event_definition_id]])
    )) {
      stop(
        "Clinical event threshold differs from the analysis range for ",
        event_definition_id, ".",
        call. = FALSE
      )
    }
  }

  primary_estimand <- config$analysis$metric_estimands$primary$id
  if (!identical(
    primary_estimand,
    registry$clinical_metric_registry$primary_estimand_id
  )) {
    stop("Primary metric estimand does not match the registry.", call. = FALSE)
  }
  sensitivity_estimands <- vapply(
    config$analysis$metric_estimands$timing_sensitivity$methods,
    `[[`,
    character(1),
    "id"
  )
  unknown_estimands <- setdiff(sensitivity_estimands, names(registry$estimands))
  if (length(unknown_estimands)) {
    stop(
      "Analysis configuration references unknown metric estimands: ",
      paste(unknown_estimands, collapse = ", "),
      call. = FALSE
    )
  }

  contract_registry <- contract$layers$patient_metrics$metric_registry
  if (!identical(contract_registry$id, registry$clinical_metric_registry$id) ||
      !identical(
        as.character(contract_registry$version),
        as.character(registry$clinical_metric_registry$version)
      )) {
    stop("Patient-metric data contract points to a different registry.", call. = FALSE)
  }
  contract_metrics <- contract$layers$patient_metrics$metrics
  contract_names <- vapply(contract_metrics, `[[`, character(1), "name")
  registry_names <- metric_registry_output_fields(registry, contract_only = TRUE)
  if (anyDuplicated(contract_names) || !setequal(contract_names, registry_names) ||
      length(contract_names) != length(registry_names)) {
    stop(
      "Patient-metric data contract and clinical registry metric sets differ.",
      call. = FALSE
    )
  }
  contract_by_name <- stats::setNames(contract_metrics, contract_names)
  for (metric_id in names(registry$metrics)) {
    metric <- registry$metrics[[metric_id]]
    if (!isTRUE(metric$contract_metric)) next
    if (!identical(contract_by_name[[metric_id]]$unit, metric$unit)) {
      stop("Patient-metric unit mismatch for ", metric_id, ".", call. = FALSE)
    }
  }

  target_map <- config$clinical_impact$threshold_crossing_target_ids
  expected_target_keys <- c("tir_pct", "cv_pct", "tbr70_pct", "tbr54_pct")
  if (!setequal(names(target_map), expected_target_keys)) {
    stop("Clinical-impact target mapping is incomplete.", call. = FALSE)
  }
  for (key in expected_target_keys) {
    target <- clinical_target_definition(registry, target_map[[key]])
    configured_value <- as.numeric(
      config$clinical_impact$threshold_crossings[[key]]
    )
    if (!identical(configured_value, as.numeric(target$threshold))) {
      stop("Clinical-impact threshold ", key, " differs from its target.", call. = FALSE)
    }
    if (!identical(
      target$population_profile_id,
      config$clinical_impact$population_profile_id
    )) {
      stop("Clinical-impact targets do not share the declared population.", call. = FALSE)
    }
  }

  configured_change_ids <- c(
    "tir_absolute_change_pp", "tbr70_absolute_change_pp",
    "tbr54_absolute_change_pp", "gmi_absolute_change",
    "mean_glucose_absolute_change_mg_dl"
  )
  for (threshold_id in configured_change_ids) {
    configured <- as.numeric(unlist(
      config$clinical_impact[[threshold_id]],
      use.names = FALSE
    ))
    registered <- as.numeric(unlist(
      registry$project_change_thresholds[[threshold_id]]$values,
      use.names = FALSE
    ))
    if (!identical(configured, registered)) {
      stop(
        "Project change threshold ", threshold_id,
        " differs from the clinical-metric registry.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

clinical_metric_manifest <- function(config) {
  registry <- clinical_metric_registry(config)
  list(
    id = registry$clinical_metric_registry$id,
    version = as.character(registry$clinical_metric_registry$version),
    path = registry$.registry_path,
    md5 = unname(tools::md5sum(registry$.registry_path)),
    primary_estimand_id = registry$clinical_metric_registry$primary_estimand_id,
    primary_population_profile_id =
      registry$clinical_metric_registry$primary_population_profile_id
  )
}
