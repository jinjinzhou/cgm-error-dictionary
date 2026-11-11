# Deterministic cleaning engine: apply a governed cleaning decision to produce
# a derived analysis layer. Raw inputs are never modified.
#
# Safety model:
#   - refuses to run without a decision file whose verdict permits execution;
#   - verifies the input files still match the audited fingerprints;
#   - independently recomputes every detection in the plan and refuses on any
#     count mismatch with the audit (drift guard);
#   - attributes each excluded record to exactly one rule under a fixed
#     precedence, logs every change with the checklist's required audit
#     fields, and reconciles rows_in = rows_retained + rows_excluded;
#   - stops before writing when exact participant-level burden exceeds the
#     policy limit and the run does not carry a designated reviewer's approval.

CLEANING_ENGINE_VERSION <- "0.1.0"

# Fixed attribution precedence: structural invalidity first, then verified
# range violations, then group-level ambiguity, then duplicate copies.
CLEANING_RULE_PRECEDENCE <- c(
  "TIME-001", "ID-001", "VALUE-002", "VALUE-004", "VALUE-001", "DUP-001"
)

read_cleaning_decision <- function(run_directory) {
  path <- file.path(run_directory, "cleaning_decision.yaml")
  if (!file.exists(path)) {
    stop(
      "No cleaning_decision.yaml in ", run_directory,
      ". Run decide_cleaning_action.R first.",
      call. = FALSE
    )
  }
  decision <- yaml::read_yaml(path)
  decision$source_path <- normalizePath(path)
  decision$source_md5 <- unname(tools::md5sum(decision$source_path))
  decision
}

verify_decision_against_run <- function(decision, run_directory) {
  recorded <- decision$audit_run$input_checksums
  for (name in names(recorded)) {
    current_path <- file.path(run_directory, name)
    if (!file.exists(current_path)) {
      stop("Audit artifact recorded in the decision is missing: ", name, call. = FALSE)
    }
    current_md5 <- unname(tools::md5sum(current_path))
    if (!identical(current_md5, recorded[[name]])) {
      stop(
        "Audit artifact `", name, "` changed after the decision was made. ",
        "Re-run the decision step.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

verify_input_fingerprints <- function(input_files, run_directory) {
  manifest_path <- file.path(run_directory, "input_file_manifest.csv")
  # Read identifiers and timestamps as text so they compare exactly.
  text_columns <- intersect(
    c("source_file", "md5", "modified_utc"),
    names(data.table::fread(manifest_path, nrows = 0L))
  )
  manifest <- data.table::fread(
    manifest_path,
    colClasses = list(character = text_columns)
  )
  recorded <- manifest[, .(source_file = normalizePath(source_file), md5)]
  current_files <- normalizePath(input_files)
  same_files <- identical(length(current_files), nrow(recorded)) &&
    all(current_files == recorded$source_file)
  # The partitioned engine can record file metadata (size and modification
  # time) instead of MD5 (execution.input_fingerprint: metadata). Compare
  # whatever the audit recorded; MD5 when present, metadata otherwise.
  method <- if (all(!is.na(recorded$md5) & nzchar(recorded$md5))) "md5" else "metadata"
  matches <- same_files && if (identical(method, "md5")) {
    all(unname(tools::md5sum(input_files)) == recorded$md5)
  } else {
    all(c("size_bytes", "modified_utc") %in% names(manifest)) && {
      info <- file.info(input_files)
      all(as.numeric(info$size) == as.numeric(manifest$size_bytes)) &&
        all(format(info$mtime, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") ==
              as.character(manifest$modified_utc))
    }
  }
  if (!isTRUE(matches)) {
    stop(
      "Input Parquet files do not match the audited fingerprints (", method, "). ",
      "The audit and its decision no longer describe these inputs; re-run the audit.",
      call. = FALSE
    )
  }
  attr(manifest, "fingerprint_method") <- method
  manifest
}

# Canonicalize raw observations with the same semantics as audit runner 0.2.0.
# Any behavioral divergence is caught by the plan-count verification, which
# compares these recomputed detections against the audit's own counts.
canonicalize_observations <- function(input_files, dataset_profile, device_profile) {
  device_glucose <- device_profile$parameters$glucose %||% NULL
  dataset <- arrow::open_dataset(input_files, format = "parquet")
  source_column_names <- unlist(dataset_profile$columns, use.names = FALSE)
  required_source_columns <- unlist(
    dataset_profile$columns[c("patient_id", "timestamp", "glucose")],
    use.names = FALSE
  )
  available_optional_columns <- intersect(source_column_names, names(dataset$schema))
  columns_to_collect <- unique(c(required_source_columns, available_optional_columns))
  data <- collect_parquet_in_file_order(input_files, columns_to_collect)
  data.table::setDT(data)
  data[, source_record_index := .I]
  for (canonical_name in names(dataset_profile$columns)) {
    source_name <- dataset_profile$columns[[canonical_name]]
    if (source_name %in% names(data)) {
      data.table::setnames(data, source_name, canonical_name)
    }
  }

  file_rows <- vapply(input_files, function(path) {
    reader <- arrow::ParquetFileReader$create(path)
    as.numeric(reader$num_rows)
  }, numeric(1))
  file_boundaries <- cumsum(file_rows)
  source_file_for_index <- function(index) {
    normalizePath(input_files)[findInterval(index - 1, c(0, file_boundaries), left.open = FALSE)]
  }

  raw_patient <- as.character(data$patient_id)
  patient_id <- trimws(raw_patient)
  invalid_patient <- is.na(patient_id) | !nzchar(patient_id)

  timezone <- dataset_profile$time$timezone
  timezone_known <- !is.na(timezone) && nzchar(timezone) && timezone != "unknown"
  parse_timezone <- if (timezone_known) timezone else "UTC"
  raw_timestamp <- data$timestamp
  # Element-wise parsing (shared helper); must stay identical to the audit
  # engines so the drift guard's count comparison remains meaningful.
  parsed_timestamp <- parse_cgm_timestamps(raw_timestamp, parse_timezone)
  invalid_timestamp <- is.na(parsed_timestamp)
  # The second clock, parsed as in the audit engines; NA when not mapped.
  system_time <- if ("system_time" %in% names(data)) {
    parse_cgm_timestamps(data$system_time, "UTC")
  } else {
    as.POSIXct(rep(NA_real_, nrow(data)), origin = "1970-01-01", tz = "UTC")
  }

  raw_glucose_token <- as.character(data$glucose)
  explicit_censor <- if ("glucose_censor" %in% names(data)) {
    tolower(trimws(as.character(data$glucose_censor)))
  } else {
    rep("", nrow(data))
  }
  normalized_token <- tolower(trimws(raw_glucose_token))
  low_tokens <- tolower(unlist(device_glucose$low_tokens %||% character(), use.names = FALSE))
  high_tokens <- tolower(unlist(device_glucose$high_tokens %||% character(), use.names = FALSE))
  inferred_censor <- data.table::fifelse(
    normalized_token %in% low_tokens,
    "low",
    data.table::fifelse(normalized_token %in% high_tokens, "high", "none")
  )
  glucose_censor <- data.table::fifelse(
    explicit_censor %in% c("low", "high"),
    explicit_censor,
    inferred_censor
  )
  glucose_numeric <- suppressWarnings(as.numeric(raw_glucose_token))
  if (device_rule_enabled(device_profile, "VALUE-003")) {
    glucose_censor <- classify_numeric_censor_codes(
      glucose_numeric, glucose_censor, device_glucose,
      dataset_profile$glucose_unit
    )
  }
  censor_mapped <- rep(FALSE, nrow(data))
  if (device_rule_enabled(device_profile, "VALUE-003")) {
    censor_mapped <- glucose_censor %in% c("low", "high")
    glucose_numeric[glucose_censor == "low"] <-
      device_glucose$primary_censor_mapping_mg_dl$low
    glucose_numeric[glucose_censor == "high"] <-
      device_glucose$primary_censor_mapping_mg_dl$high
  }

  glucose_unit <- tolower(gsub(" ", "", dataset_profile$glucose_unit))
  unit_supported <- glucose_unit %in% c("mg/dl", "mgdl", "mmol/l", "mmoll")
  if (!unit_supported) {
    stop(
      "The declared glucose unit `", dataset_profile$glucose_unit,
      "` is unsupported; cleaning cannot interpret values.",
      call. = FALSE
    )
  }
  unit_is_mmol <- glucose_unit %in% c("mmol/l", "mmoll")
  unit_converted <- rep(FALSE, nrow(data))
  if (unit_is_mmol) {
    unit_converted <- glucose_censor == "none" & is.finite(glucose_numeric)
    glucose_numeric[unit_converted] <- glucose_numeric[unit_converted] * 18
  }
  invalid_glucose <- !is.finite(glucose_numeric) & glucose_censor == "none"

  canonical <- data.table::data.table(
    source_record_index = data$source_record_index,
    source_file = source_file_for_index(data$source_record_index),
    patient_id = patient_id,
    raw_patient_id = raw_patient,
    timestamp = parsed_timestamp,
    system_time = system_time,
    raw_timestamp = as.character(raw_timestamp),
    raw_glucose = if ("glucose_original" %in% names(data)) {
      as.character(data$glucose_original)
    } else {
      raw_glucose_token
    },
    glucose_token = raw_glucose_token,
    glucose_censor = glucose_censor,
    glucose_mg_dl = glucose_numeric,
    invalid_patient = invalid_patient,
    invalid_timestamp = invalid_timestamp,
    invalid_glucose = invalid_glucose,
    censor_mapped = censor_mapped,
    unit_converted = unit_converted
  )
  list(canonical = canonical, unit_is_mmol = unit_is_mmol)
}

# Recompute the detection sets for every plan rule. Returns a named list of
# integer vectors of source_record_index values to exclude per rule, plus the
# per-rule detected "affected record" counts using the audit's own counting
# conventions for the count comparison.
recompute_plan_detections <- function(canonical, device_profile) {
  device_glucose <- device_profile$parameters$glucose %||% NULL
  detections <- list()
  audit_counts <- list()

  detections[["TIME-001"]] <- canonical[invalid_timestamp == TRUE, source_record_index]
  audit_counts[["TIME-001"]] <- length(detections[["TIME-001"]])

  detections[["ID-001"]] <- canonical[invalid_patient == TRUE, source_record_index]
  audit_counts[["ID-001"]] <- length(detections[["ID-001"]])

  detections[["VALUE-002"]] <- canonical[invalid_glucose == TRUE, source_record_index]
  audit_counts[["VALUE-002"]] <- length(detections[["VALUE-002"]])

  if (!is.null(device_glucose$analytical_min_mg_dl)) {
    detections[["VALUE-004"]] <- canonical[
      is.finite(glucose_mg_dl) &
        (glucose_mg_dl < device_glucose$analytical_min_mg_dl |
           glucose_mg_dl > device_glucose$analytical_max_mg_dl),
      source_record_index
    ]
    audit_counts[["VALUE-004"]] <- length(detections[["VALUE-004"]])
  }

  valid_for_keys <- canonical[
    invalid_patient == FALSE & invalid_timestamp == FALSE &
      invalid_glucose == FALSE & is.finite(glucose_mg_dl)
  ]

  conflict_members <- valid_for_keys[
    , if (data.table::uniqueN(glucose_mg_dl) > 1L) .SD,
    by = .(patient_id, timestamp, system_time)
  ]
  detections[["VALUE-001"]] <- conflict_members$source_record_index
  audit_counts[["VALUE-001"]] <- nrow(conflict_members)

  duplicate_extras <- valid_for_keys[
    , if (.N > 1L) .SD[source_record_index != min(source_record_index)],
    by = .(patient_id, timestamp, system_time, glucose_mg_dl)
  ]
  detections[["DUP-001"]] <- duplicate_extras$source_record_index
  audit_counts[["DUP-001"]] <- nrow(duplicate_extras)

  list(detections = detections, audit_counts = audit_counts)
}

verify_plan_counts <- function(decision, recomputed) {
  for (item in decision$plan) {
    if (!item$action %in% c("exclude_record", "exclude_conflict_group")) next
    id <- item$rule_id
    recomputed_count <- recomputed$audit_counts[[id]]
    if (is.null(recomputed_count)) {
      stop(
        "The decision plans `", id, "` but the cleaning engine has no ",
        "deterministic handler for it. Refusing to improvise.",
        call. = FALSE
      )
    }
    planned <- as.numeric(item$planned_excluded_records)
    if (!identical(as.numeric(recomputed_count), planned)) {
      stop(
        "Detection drift for ", id, ": the audit recorded ", planned,
        " affected records but the cleaning engine recomputed ",
        recomputed_count, ". Refusing to apply a plan that no longer matches ",
        "the data.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

apply_cleaning_plan <- function(canonical, decision, checklist, run_id,
                                recomputed) {
  planned_rules <- vapply(decision$plan, function(x) x$rule_id, character(1))
  planned_action <- stats::setNames(
    vapply(decision$plan, function(x) x$action, character(1)),
    planned_rules
  )
  exclusion_rules <- intersect(CLEANING_RULE_PRECEDENCE, planned_rules)
  rule_by_id <- stats::setNames(
    checklist$rules,
    vapply(checklist$rules, `[[`, character(1), "id")
  )

  n <- nrow(canonical)
  primary_rule <- rep(NA_character_, n)
  all_matched_rules <- rep("", n)
  for (id in exclusion_rules) {
    hit <- canonical$source_record_index %in% recomputed$detections[[id]]
    primary_rule[hit & is.na(primary_rule)] <- id
    all_matched_rules[hit] <- ifelse(
      nzchar(all_matched_rules[hit]),
      paste0(all_matched_rules[hit], ";", id),
      id
    )
  }
  excluded_mask <- !is.na(primary_rule)

  standardize_unit <- "FILE-003" %in% planned_rules
  standardize_censor <- "VALUE-003" %in% planned_rules

  retained <- canonical[excluded_mask == FALSE]
  cleaning_status <- rep("unchanged", nrow(retained))
  applied_rules <- vector("list", nrow(retained))
  if (standardize_unit) {
    hit <- retained$unit_converted
    cleaning_status[hit] <- "standardized"
    applied_rules[hit] <- lapply(applied_rules[hit], function(x) c(x, "FILE-003"))
  }
  if (standardize_censor) {
    hit <- retained$censor_mapped
    cleaning_status[hit] <- "standardized"
    applied_rules[hit] <- lapply(applied_rules[hit], function(x) c(x, "VALUE-003"))
  }
  applied_rules <- lapply(applied_rules, function(x) if (is.null(x)) character() else x)
  applied_rules_joined <- vapply(applied_rules, paste, character(1), collapse = ";")

  cleaned <- data.table::data.table(
    patient_id = retained$patient_id,
    timestamp = retained$timestamp,
    glucose_mg_dl = retained$glucose_mg_dl,
    source_record_id = as.character(retained$source_record_index),
    cleaning_status = cleaning_status,
    applied_rule_ids = applied_rules_joined,
    timestamp_original = retained$timestamp,
    glucose_original = retained$raw_glucose,
    glucose_censor = retained$glucose_censor,
    pipeline_version = CLEANING_ENGINE_VERSION,
    processing_run_id = run_id
  )
  # Keep the second clock when one was mapped, so the verification re-audit
  # compares both clocks for DUP-001 and VALUE-001 as the audit did.
  if (any(!is.na(canonical$system_time))) {
    cleaned[, system_time := retained$system_time]
  }

  build_log_rows <- function(rows, rule_ids, action, disposition,
                             standardized_glucose, action_reason) {
    if (!nrow(rows)) return(NULL)
    data.table::data.table(
      rule_id = rule_ids,
      checklist_version = checklist$checklist$version,
      patient_id = rows$patient_id,
      source_file = rows$source_file,
      source_record_id = as.character(rows$source_record_index),
      original_timestamp = rows$raw_timestamp,
      original_glucose = rows$raw_glucose,
      standardized_timestamp = format(
        rows$timestamp, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
      ),
      standardized_glucose = standardized_glucose,
      error_category = vapply(rule_ids, function(id) {
        rule_by_id[[id]]$category %||% NA_character_
      }, character(1)),
      certainty = vapply(rule_ids, function(id) {
        rule_by_id[[id]]$certainty %||% NA_character_
      }, character(1)),
      action = action,
      action_applied = TRUE,
      action_reason = action_reason,
      disposition = disposition,
      all_matched_rule_ids = rows$all_matched_rule_ids,
      processing_run_id = run_id,
      software_version = CLEANING_ENGINE_VERSION
    )
  }

  excluded <- canonical[excluded_mask == TRUE]
  excluded[, all_matched_rule_ids := all_matched_rules[excluded_mask]]
  excluded[, primary_rule_id := primary_rule[excluded_mask]]
  exclusion_log <- build_log_rows(
    excluded,
    rule_ids = excluded$primary_rule_id,
    action = unname(planned_action[excluded$primary_rule_id]),
    disposition = "excluded",
    standardized_glucose = NA_character_,
    action_reason = vapply(excluded$primary_rule_id, function(id) {
      paste0(
        "Excluded from the derived layer under the governed decision plan (",
        id, "); raw input is unchanged."
      )
    }, character(1))
  )

  standardized_rows <- retained[cleaning_status == "standardized"]
  standardized_rows[, all_matched_rule_ids := applied_rules_joined[
    cleaning_status == "standardized"
  ]]
  standardization_log <- if (nrow(standardized_rows)) {
    primary_standardize <- vapply(
      strsplit(standardized_rows$all_matched_rule_ids, ";"),
      `[[`, character(1), 1L
    )
    build_log_rows(
      standardized_rows,
      rule_ids = primary_standardize,
      action = "standardize",
      disposition = "standardized",
      standardized_glucose = as.character(standardized_rows$glucose_mg_dl),
      action_reason = paste0(
        "Retained with governed standardization; original representation ",
        "is preserved in glucose_original and glucose_censor."
      )
    )
  } else {
    NULL
  }

  cleaning_log <- data.table::rbindlist(
    Filter(Negate(is.null), list(exclusion_log, standardization_log)),
    use.names = TRUE
  )

  primary_attribution <- if (nrow(excluded)) {
    excluded[, .N, by = primary_rule_id][order(primary_rule_id)]
  } else {
    data.table::data.table(primary_rule_id = character(), N = integer())
  }

  list(
    cleaned = cleaned,
    cleaning_log = cleaning_log,
    excluded = excluded,
    primary_attribution = primary_attribution
  )
}

exact_participant_burden <- function(canonical, excluded) {
  valid_time_denominator <- canonical[
    invalid_patient == FALSE & invalid_timestamp == FALSE,
    .(n_records_with_valid_time = .N),
    by = patient_id
  ]
  excluded_by_participant <- excluded[
    invalid_patient == FALSE,
    .(excluded_records = .N),
    by = patient_id
  ]
  merged <- merge(
    valid_time_denominator, excluded_by_participant,
    by = "patient_id", all = TRUE
  )
  merged[is.na(excluded_records), excluded_records := 0L]
  merged[, excluded_pct := data.table::fifelse(
    is.finite(n_records_with_valid_time) & n_records_with_valid_time > 0,
    100 * excluded_records / n_records_with_valid_time,
    NA_real_
  )]
  merged[]
}
