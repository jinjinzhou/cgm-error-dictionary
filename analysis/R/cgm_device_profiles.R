read_device_profile_registry <- function(config) {
  registry_path <- resolve_config_path(
    config$project$device_profiles_path,
    config$.config_path,
    must_work = TRUE
  )
  registry <- yaml::read_yaml(registry_path)
  registry$.registry_path <- registry_path
  registry
}

validate_device_profile_registry <- function(registry, checklist) {
  required_top <- c("device_profile_registry", "profiles")
  missing_top <- setdiff(required_top, names(registry))
  if (length(missing_top)) {
    stop(
      "Device-profile registry is missing: ",
      paste(missing_top, collapse = ", "),
      call. = FALSE
    )
  }
  metadata <- registry$device_profile_registry
  required_metadata <- c(
    "id", "version", "default_profile_id", "device_dependent_rule_ids"
  )
  missing_metadata <- setdiff(required_metadata, names(metadata))
  if (length(missing_metadata)) {
    stop(
      "Device-profile registry metadata is missing: ",
      paste(missing_metadata, collapse = ", "),
      call. = FALSE
    )
  }
  if (is.null(registry$profiles[[metadata$default_profile_id]])) {
    stop("Default device profile does not resolve: ", metadata$default_profile_id, call. = FALSE)
  }

  checklist_ids <- vapply(checklist$rules, `[[`, character(1), "id")
  unresolved_device_rules <- setdiff(
    unlist(metadata$device_dependent_rule_ids, use.names = FALSE),
    checklist_ids
  )
  if (length(unresolved_device_rules)) {
    stop(
      "Device-dependent rule IDs do not resolve in the checklist: ",
      paste(unresolved_device_rules, collapse = ", "),
      call. = FALSE
    )
  }

  allowed_statuses <- c(
    "unverified", "authoritative_documented", "project_qualified"
  )
  allowed_policies <- c("not_executed", "execute_listed")
  for (profile_id in names(registry$profiles)) {
    profile <- registry$profiles[[profile_id]]
    required_profile <- c(
      "title", "verification_status", "identity", "source_ids",
      "device_dependent_rule_policy", "enabled_rule_ids", "parameters",
      "limitations"
    )
    missing_profile <- setdiff(required_profile, names(profile))
    if (length(missing_profile)) {
      stop(
        "Device profile ", profile_id, " is missing: ",
        paste(missing_profile, collapse = ", "),
        call. = FALSE
      )
    }
    if (!profile$verification_status %in% allowed_statuses) {
      stop("Device profile ", profile_id, " has an invalid verification status.", call. = FALSE)
    }
    if (!profile$device_dependent_rule_policy %in% allowed_policies) {
      stop("Device profile ", profile_id, " has an invalid rule policy.", call. = FALSE)
    }
    enabled <- unlist(profile$enabled_rule_ids, use.names = FALSE)
    undeclared <- setdiff(enabled, metadata$device_dependent_rule_ids)
    if (length(undeclared)) {
      stop(
        "Device profile ", profile_id,
        " enables rules outside the device-dependent registry: ",
        paste(undeclared, collapse = ", "),
        call. = FALSE
      )
    }
    if (identical(profile$device_dependent_rule_policy, "not_executed") && length(enabled)) {
      stop("A not_executed device profile cannot enable device-dependent rules.", call. = FALSE)
    }
    if (!identical(profile$device_dependent_rule_policy, "execute_listed")) next

    acquisition <- profile$parameters$acquisition
    glucose <- profile$parameters$glucose
    if (is.null(acquisition) || is.null(glucose)) {
      stop("Executable device profile ", profile_id, " requires acquisition and glucose parameters.", call. = FALSE)
    }
    numeric_acquisition <- unlist(acquisition, use.names = TRUE)
    if (!length(numeric_acquisition) || any(!is.finite(as.numeric(numeric_acquisition))) ||
        any(as.numeric(numeric_acquisition) <= 0)) {
      stop("Device profile ", profile_id, " has invalid acquisition parameters.", call. = FALSE)
    }
    if (acquisition$expected_interval_lower_minutes >
        acquisition$expected_interval_upper_minutes ||
        acquisition$expected_interval_upper_minutes >
        acquisition$regularity_upper_minutes ||
        acquisition$regularity_upper_minutes > acquisition$gap_threshold_minutes) {
      stop("Device profile ", profile_id, " has inconsistent interval thresholds.", call. = FALSE)
    }
    if (glucose$reportable_min_mg_dl > glucose$reportable_max_mg_dl ||
        glucose$analytical_min_mg_dl > glucose$reportable_min_mg_dl ||
        glucose$analytical_max_mg_dl < glucose$reportable_max_mg_dl) {
      stop("Device profile ", profile_id, " has inconsistent glucose bounds.", call. = FALSE)
    }
    if (glucose$primary_censor_mapping_mg_dl$low != glucose$analytical_min_mg_dl ||
        glucose$primary_censor_mapping_mg_dl$high != glucose$analytical_max_mg_dl) {
      stop("Device profile ", profile_id, " has inconsistent censor mappings.", call. = FALSE)
    }
    codes <- glucose$numeric_censor_codes_mg_dl
    if (!is.null(codes) && (
      codes$low != glucose$primary_censor_mapping_mg_dl$low ||
        codes$high != glucose$primary_censor_mapping_mg_dl$high)) {
      stop("Device profile ", profile_id, " has numeric censor codes that differ from its censor mapping.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

resolve_device_profile <- function(dataset_profile, registry) {
  profile_id <- dataset_profile$device$profile_id %||% NULL
  if (is.null(profile_id) || length(profile_id) != 1L || is.na(profile_id) ||
      !nzchar(trimws(as.character(profile_id)))) {
    stop("Dataset profile field `device.profile_id` must contain one nonempty value.", call. = FALSE)
  }
  profile_id <- as.character(profile_id)
  profile <- registry$profiles[[profile_id]]
  if (is.null(profile)) {
    stop(
      "Unknown device profile: ", profile_id,
      ". Use `unverified` until a source-specific profile is governed.",
      call. = FALSE
    )
  }
  profile$id <- profile_id
  profile$registry_version <- registry$device_profile_registry$version
  profile
}

device_rule_enabled <- function(device_profile, rule_id) {
  identical(device_profile$device_dependent_rule_policy, "execute_listed") &&
    rule_id %in% unlist(device_profile$enabled_rule_ids, use.names = FALSE)
}

device_profile_manifest <- function(device_profile) {
  list(
    profile_id = device_profile$id,
    title = device_profile$title,
    verification_status = device_profile$verification_status,
    identity = device_profile$identity,
    enabled_rule_ids = unlist(device_profile$enabled_rule_ids, use.names = FALSE),
    source_ids = unlist(device_profile$source_ids, use.names = FALSE),
    limitations = unlist(device_profile$limitations, use.names = FALSE)
  )
}

# VALUE-003: a source that writes Low/High as numeric codes (for example 39 and
# 401 mg/dL in Dexcom exports) is censored exactly like the Low/High token.
# Applies only to readings in mg/dL with no recognized censor state yet, and
# only when the device profile declares the numeric codes.
classify_numeric_censor_codes <- function(glucose_numeric, glucose_censor,
                                          device_glucose, declared_unit) {
  codes <- device_glucose$numeric_censor_codes_mg_dl
  unit_is_mg_dl <- tolower(gsub(" ", "", declared_unit %||% "")) %in% c("mg/dl", "mgdl")
  if (is.null(codes) || !unit_is_mg_dl) return(glucose_censor)
  uncensored <- glucose_censor == "none" & is.finite(glucose_numeric)
  glucose_censor[uncensored & glucose_numeric == codes$low] <- "low"
  glucose_censor[uncensored & glucose_numeric == codes$high] <- "high"
  glucose_censor
}
