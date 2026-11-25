workflow_source_file <- tryCatch(
  normalizePath(sys.frame(1)$ofile, mustWork = TRUE),
  error = function(...) NA_character_
)
if (!exists("read_clinical_metric_registry", mode = "function") &&
    length(workflow_source_file) == 1L && !is.na(workflow_source_file)) {
  source(file.path(dirname(workflow_source_file), "cgm_clinical_metrics.R"))
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

assert_cgm_dependencies <- function() {
  required <- c("arrow", "dplyr", "tidyr", "yaml", "jsonlite", "rlang")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop(
      "Missing required R packages: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

is_absolute_path <- function(path) {
  grepl("^/", path) || grepl("^[A-Za-z]:[/\\\\]", path)
}

# Element-wise timestamp parsing with per-element format fallback.
#
# as.POSIXct(tryFormats = ...) is all-or-nothing: a single element that the
# first format cannot parse (for example a daylight-saving spring-forward
# instant that does not exist in the declared timezone) makes R fall through
# to the next format for EVERY element, and the date-only "%Y-%m-%d" format
# accepts trailing text, silently collapsing every timestamp in the dataset
# to midnight and fabricating massive duplicate/conflict findings. Here each
# element keeps the first format that parses it, unparseable elements stay
# NA (a TIME-001 finding), and mixed-format sources parse correctly.
#
# Zone handling:
#   - A trailing "Z" or an explicit UTC offset ("+00:00", "-07:00", "+0530")
#     identifies the instant on its own, so it is honoured regardless of the
#     declared dataset timezone. The declared timezone applies only to wall
#     times that carry no zone designator.
#   - A wall time that does not exist in the declared timezone (a
#     daylight-saving spring-forward gap, such as 02:30 on the change date)
#     stays NA. Some platforms silently shift such a time by one hour, which
#     can fabricate a duplicate of the real reading an hour earlier; the
#     round-trip check below makes the behaviour identical on every platform.
parse_cgm_timestamps <- function(values, timezone) {
  if (inherits(values, "POSIXct")) return(as.POSIXct(values))
  if (inherits(values, "Date")) return(as.POSIXct(values, tz = timezone))
  text <- trimws(as.character(values))
  parsed <- as.POSIXct(rep(NA_real_, length(text)),
                       origin = "1970-01-01", tz = timezone)
  remaining <- !is.na(text) & nzchar(text)
  # Each format is gated by a full-string pattern because strptime ignores
  # trailing characters: without the gate, "%Y-%m-%d" would "successfully"
  # parse a full timestamp whose time-of-day failed (for example a
  # daylight-saving spring-forward instant) and silently turn it into
  # midnight. A pattern-matched element that still fails to parse is a
  # genuinely invalid instant and stays NA.
  date_part <- "\\d{4}-\\d{1,2}-\\d{1,2}"
  time_part <- "\\d{1,2}:\\d{1,2}:\\d{1,2}(\\.\\d+)?"
  offset_part <- "[+-]\\d{2}:?\\d{2}"
  timestamp_formats <- list(
    list(pattern = paste0("^", date_part, "[T ]", time_part, offset_part, "$"),
         zone = "offset"),
    list(pattern = paste0("^", date_part, "[T ]", time_part, "Z$"),
         zone = "utc"),
    list(pattern = paste0("^", date_part, "[T ]", time_part, "$"),
         zone = "declared"),
    list(pattern = paste0("^", date_part, "$"),
         zone = "declared")
  )
  for (entry in timestamp_formats) {
    if (!any(remaining)) break
    candidate <- remaining & grepl(entry$pattern, text, perl = TRUE)
    if (!any(candidate)) next
    candidate_text <- text[candidate]
    offset_seconds <- rep(0, length(candidate_text))
    if (identical(entry$zone, "offset")) {
      offset_text <- regmatches(
        candidate_text, regexpr(paste0(offset_part, "$"), candidate_text)
      )
      offset_digits <- gsub(":", "", offset_text)
      offset_hours <- as.integer(substr(offset_digits, 2, 3))
      offset_minutes <- as.integer(substr(offset_digits, 4, 5))
      offset_sign <- ifelse(substr(offset_digits, 1, 1) == "-", -1, 1)
      offset_seconds <- offset_sign * (offset_hours * 3600 + offset_minutes * 60)
      offset_seconds[offset_hours > 14 | offset_minutes > 59] <- NA_real_
      candidate_text <- sub(paste0(offset_part, "$"), "", candidate_text)
    } else if (identical(entry$zone, "utc")) {
      candidate_text <- substr(candidate_text, 1, nchar(candidate_text) - 1L)
    }
    wall_timezone <- if (identical(entry$zone, "declared")) timezone else "UTC"
    wall_text <- candidate_text
    attempt <- as.POSIXct(rep(NA_real_, length(wall_text)),
                          origin = "1970-01-01", tz = wall_timezone)
    has_t <- grepl("T", wall_text, fixed = TRUE)
    has_space <- !has_t & grepl(" ", wall_text, fixed = TRUE)
    date_only <- !has_t & !has_space
    for (shape in list(
      list(rows = has_t, format = "%Y-%m-%dT%H:%M:%OS"),
      list(rows = has_space, format = "%Y-%m-%d %H:%M:%OS"),
      list(rows = date_only, format = "%Y-%m-%d")
    )) {
      if (any(shape$rows)) {
        attempt[shape$rows] <- suppressWarnings(as.POSIXct(
          wall_text[shape$rows],
          tz = wall_timezone,
          format = shape$format
        ))
      }
    }
    # UTC has no daylight-saving gaps, so the round-trip check is only needed
    # for wall times read in a declared non-UTC timezone.
    if (!identical(wall_timezone, "UTC")) {
      attempt[!timestamp_wall_clock_matches(wall_text, attempt, wall_timezone)] <- NA
    }
    parsed[candidate] <- attempt - offset_seconds
    remaining[candidate] <- FALSE
  }
  parsed
}

# TRUE where the parsed instant, shown in `timezone`, has exactly the
# calendar date and wall-clock fields written in the text. FALSE for times
# that do not exist in that timezone (spring-forward gaps) or that a platform
# normalised into a different date or hour.
timestamp_wall_clock_matches <- function(wall_text, parsed, timezone) {
  matches <- rep(FALSE, length(wall_text))
  # Fast path for zero-padded text, the usual export form: compare the text
  # with the parsed instant formatted back in the same timezone.
  padded_time <- grepl("^\\d{4}-\\d{2}-\\d{2}[T ]\\d{2}:\\d{2}:\\d{2}", wall_text,
                       perl = TRUE)
  padded_date <- grepl("^\\d{4}-\\d{2}-\\d{2}$", wall_text, perl = TRUE)
  if (any(padded_time)) {
    matches[padded_time] <- !is.na(parsed[padded_time]) &
      format(parsed[padded_time], "%Y-%m-%d %H:%M:%S", tz = timezone) ==
        chartr("T", " ", substr(wall_text[padded_time], 1, 19))
  }
  if (any(padded_date)) {
    matches[padded_date] <- !is.na(parsed[padded_date]) &
      format(parsed[padded_date], "%Y-%m-%d %H:%M:%S", tz = timezone) ==
        paste(wall_text[padded_date], "00:00:00")
  }
  other <- !(padded_time | padded_date)
  if (any(other)) {
    matches[other] <- timestamp_wall_clock_fields_match(
      wall_text[other], parsed[other], timezone
    )
  }
  matches[is.na(matches)] <- FALSE
  matches
}

# Field-by-field comparison for text that is not zero-padded (for example
# "2026-3-8 2:30:00").
timestamp_wall_clock_fields_match <- function(wall_text, parsed, timezone) {
  fields <- regmatches(wall_text, gregexpr("\\d+(\\.\\d+)?", wall_text))
  expected <- t(vapply(fields, function(parts) {
    numbers <- as.numeric(parts)
    c(numbers, rep(0, 6 - length(numbers)))[1:6]
  }, numeric(6)))
  local <- as.POSIXlt(parsed, tz = timezone)
  matches <- !is.na(parsed) &
    local$year + 1900 == expected[, 1] &
    local$mon + 1 == expected[, 2] &
    local$mday == expected[, 3] &
    local$hour == expected[, 4] &
    local$min == expected[, 5] &
    floor(local$sec) == floor(expected[, 6])
  matches[is.na(matches)] <- FALSE
  matches
}

# Canonicalize a path even when its final directory does not exist yet. This
# resolves symlinked ancestors such as macOS /var -> /private/var, which is
# necessary for reliable input/output containment checks before creating files.
normalize_candidate_path <- function(path) {
  candidate <- path.expand(path)
  if (file.exists(candidate) || dir.exists(candidate)) {
    return(normalizePath(candidate, mustWork = TRUE))
  }
  suffix <- character()
  ancestor <- candidate
  repeat {
    parent <- dirname(ancestor)
    if (identical(parent, ancestor)) {
      stop("No existing ancestor was found for path: ", path, call. = FALSE)
    }
    suffix <- c(basename(ancestor), suffix)
    ancestor <- parent
    if (file.exists(ancestor) || dir.exists(ancestor)) break
  }
  normalized <- normalizePath(ancestor, mustWork = TRUE)
  for (component in suffix) normalized <- file.path(normalized, component)
  normalized
}

resolve_config_path <- function(path, config_path, must_work = FALSE) {
  if (is.null(path) || is.na(path) || !nzchar(path)) {
    return(NULL)
  }
  resolved <- if (is_absolute_path(path)) {
    path
  } else {
    file.path(dirname(normalizePath(config_path, mustWork = TRUE)), path)
  }
  normalizePath(resolved, mustWork = must_work)
}

read_analysis_config <- function(config_path) {
  assert_cgm_dependencies()
  config_path <- normalizePath(config_path, mustWork = TRUE)
  config <- yaml::read_yaml(config_path)
  config$.config_path <- config_path
  config$.config_dir <- dirname(config_path)
  config$.analysis_root <- dirname(dirname(config_path))
  if (!exists("read_clinical_metric_registry", mode = "function")) {
    source(file.path(
      config$.analysis_root,
      "R",
      "cgm_clinical_metrics.R"
    ))
  }
  if (is.null(config$project$clinical_metrics_path)) {
    stop(
      "Analysis configuration must declare project.clinical_metrics_path.",
      call. = FALSE
    )
  }
  config$.clinical_metric_registry <- read_clinical_metric_registry(config)
  validate_clinical_metric_registry(config$.clinical_metric_registry)
  config
}

read_quality_checklist <- function(config) {
  checklist_path <- resolve_config_path(
    config$project$checklist_path,
    config$.config_path,
    must_work = TRUE
  )
  yaml::read_yaml(checklist_path)
}

read_data_contract <- function(config) {
  contract_path <- resolve_config_path(
    config$project$data_contract_path,
    config$.config_path,
    must_work = TRUE
  )
  yaml::read_yaml(contract_path)
}

validate_data_contract <- function(contract) {
  required_top <- c(
    "contract",
    "layers",
    "parquet_requirements",
    "validation",
    "versioning"
  )
  missing_top <- setdiff(required_top, names(contract))
  if (length(missing_top)) {
    stop(
      "Data contract is missing: ",
      paste(missing_top, collapse = ", "),
      call. = FALSE
    )
  }
  required_layers <- c(
    "observations_raw",
    "observations_cleaned",
    "quality_issues",
    "patient_metrics"
  )
  missing_layers <- setdiff(required_layers, names(contract$layers))
  if (length(missing_layers)) {
    stop(
      "Data contract is missing layers: ",
      paste(missing_layers, collapse = ", "),
      call. = FALSE
    )
  }

  pairing_contract <- contract$layers$patient_metrics$pairing_contract
  required_pairing <- c(
    "population_source",
    "analysis_population",
    "raw_only_policy",
    "cleaned_only_policy",
    "missing_metric_imputation",
    "required_reporting"
  )
  if (!is.list(pairing_contract)) {
    stop(
      "Patient-metrics contract must declare pairing_contract.",
      call. = FALSE
    )
  }
  missing_pairing <- setdiff(required_pairing, names(pairing_contract))
  if (length(missing_pairing)) {
    stop(
      "Patient-metrics pairing contract is missing: ",
      paste(missing_pairing, collapse = ", "),
      call. = FALSE
    )
  }

  issue_fields <- contract$layers$quality_issues$required_fields
  issue_field_names <- vapply(issue_fields, `[[`, character(1), "name")
  required_issue_fields <- c(
    "issue_id", "rule_id", "scope", "action", "result_status",
    "checklist_version", "processing_run_id", "pipeline_version"
  )
  missing_issue_fields <- setdiff(required_issue_fields, issue_field_names)
  if (length(missing_issue_fields)) {
    stop(
      "Quality-issues contract is missing required fields: ",
      paste(missing_issue_fields, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

validate_quality_checklist <- function(checklist) {
  required_top <- c("checklist", "rules", "reporting_contract")
  missing_top <- setdiff(required_top, names(checklist))
  if (length(missing_top)) {
    stop("Checklist is missing: ", paste(missing_top, collapse = ", "), call. = FALSE)
  }

  required_rule_fields <- c(
    "id", "label", "category", "scope", "severity", "certainty",
    "implementation_status", "automation",
    "required_fields", "detection", "parameters", "default_action",
    "modifies", "clinical_risk", "report"
  )
  missing_by_rule <- lapply(checklist$rules, function(rule) {
    setdiff(required_rule_fields, names(rule))
  })
  invalid <- which(lengths(missing_by_rule) > 0L)
  if (length(invalid)) {
    details <- vapply(invalid, function(i) {
      paste0(
        checklist$rules[[i]]$id %||% paste0("rule_", i),
        ": ",
        paste(missing_by_rule[[i]], collapse = ", ")
      )
    }, character(1))
    stop("Invalid checklist rules: ", paste(details, collapse = "; "), call. = FALSE)
  }

  ids <- vapply(checklist$rules, `[[`, character(1), "id")
  if (anyDuplicated(ids)) {
    stop("Checklist rule IDs must be unique.", call. = FALSE)
  }

  declared <- checklist$checklist
  allowed_values <- list(
    scope = unlist(declared$scopes, use.names = FALSE),
    severity = names(declared$severities),
    certainty = names(declared$certainty_levels),
    implementation_status = names(declared$implementation_statuses),
    automation = names(declared$automation_levels),
    default_action = unlist(declared$actions, use.names = FALSE)
  )
  for (field in names(allowed_values)) {
    observed <- unique(vapply(
      checklist$rules,
      function(rule) as.character(rule[[field]]),
      character(1)
    ))
    invalid_values <- setdiff(observed, allowed_values[[field]])
    if (length(invalid_values)) {
      stop(
        "Checklist field ", field, " uses undeclared values: ",
        paste(invalid_values, collapse = ", "),
        call. = FALSE
      )
    }
  }

  unmapped_actions <- setdiff(
    unlist(declared$actions, use.names = FALSE),
    names(declared$action_families)
  )
  if (length(unmapped_actions)) {
    stop(
      "Checklist actions lack action-family mappings: ",
      paste(unmapped_actions, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

collapse_yaml_value <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return("")
  }
  if (is.atomic(x)) {
    return(paste(as.character(x), collapse = " | "))
  }
  as.character(jsonlite::toJSON(
    x,
    auto_unbox = TRUE,
    null = "null"
  ))
}

checklist_to_data_frame <- function(checklist) {
  validate_quality_checklist(checklist)
  rows <- lapply(checklist$rules, function(rule) {
    data.frame(
      rule_id = rule$id,
      label = rule$label,
      category = rule$category,
      scope = rule$scope,
      severity = rule$severity,
      certainty = rule$certainty,
      implementation_status = as.character(rule$implementation_status),
      automation = as.character(rule$automation),
      required_fields = collapse_yaml_value(rule$required_fields),
      detection = rule$detection,
      parameters = collapse_yaml_value(rule$parameters),
      default_action = rule$default_action,
      modifies = rule$modifies,
      clinical_risk = collapse_yaml_value(rule$clinical_risk),
      report = collapse_yaml_value(rule$report),
      stringsAsFactors = FALSE
    )
  })
  dplyr::bind_rows(rows)
}

export_checklist_csv <- function(config, checklist) {
  output_path <- resolve_config_path(
    config$outputs$checklist_csv,
    config$.config_path,
    must_work = FALSE
  )
  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(
    checklist_to_data_frame(checklist),
    output_path,
    row.names = FALSE,
    na = ""
  )
  output_path
}

validate_dataset_spec <- function(spec, label) {
  if (is.null(spec$path) || is.na(spec$path) || !nzchar(spec$path)) {
    stop(label, " path is not configured.", call. = FALSE)
  }
  required_mappings <- c("patient_id", "timestamp", "glucose")
  missing_mappings <- setdiff(required_mappings, names(spec$columns))
  if (length(missing_mappings)) {
    stop(
      label,
      " is missing column mappings: ",
      paste(missing_mappings, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

parquet_sources <- function(path) {
  if (!dir.exists(path)) {
    return(path)
  }
  files <- sort(list.files(
    path,
    pattern = "[.]parquet$",
    recursive = TRUE,
    full.names = TRUE
  ))
  if (!length(files)) {
    stop("No Parquet files found under ", path, call. = FALSE)
  }
  files
}

open_standardized_parquet <- function(spec, config_path, label = "dataset") {
  assert_cgm_dependencies()
  validate_dataset_spec(spec, label)
  path <- resolve_config_path(spec$path, config_path, must_work = TRUE)
  dataset <- arrow::open_dataset(
    parquet_sources(path),
    format = spec$format %||% "parquet"
  )

  mapped <- unlist(spec$columns[c("patient_id", "timestamp", "glucose")])
  missing_columns <- setdiff(mapped, names(dataset$schema))
  if (length(missing_columns)) {
    stop(
      label,
      " does not contain mapped columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  patient_col <- rlang::sym(spec$columns$patient_id)
  timestamp_col <- rlang::sym(spec$columns$timestamp)
  glucose_col <- rlang::sym(spec$columns$glucose)

  dataset |>
    dplyr::transmute(
      patient_id = as.character(!!patient_col),
      timestamp = !!timestamp_col,
      glucose_mg_dl = as.numeric(!!glucose_col)
    )
}

compute_raw_anchors <- function(raw_dataset, window_days) {
  anchors <- raw_dataset |>
    dplyr::filter(!is.na(patient_id), !is.na(timestamp)) |>
    dplyr::group_by(patient_id) |>
    dplyr::summarise(window_start = min(timestamp), .groups = "drop") |>
    dplyr::mutate(
      window_end = window_start +
        as.difftime(window_days * 24 * 60 * 60, units = "secs")
    )
  anchors
}

metric_column_names <- function() {
  c(
    "n_records", "active_days", "record_coverage_pct",
    "mean_glucose", "median_glucose", "sd_glucose", "cv_pct", "gmi",
    "tir_70_180_pct", "titr_70_140_pct",
    "tbr_70_pct", "tbr_54_pct",
    "tar_180_pct", "tar_250_pct"
  )
}

metric_provenance_column_names <- function() {
  c(
    "data_version", "estimand_id", "expected_interval_minutes",
    "maximum_gap_minutes", "analysis_window_start", "analysis_window_end",
    "represented_minutes", "n_contributing_values",
    "metric_configuration_version", "clinical_population_profile_id",
    "coverage_measure_id"
  )
}

compute_patient_metrics_arrow <- function(
    dataset,
    anchors,
    config,
    dataset_label = "dataset") {
  metric_parameters <- metric_registry_parameters(config)
  ranges <- metric_parameters$ranges
  window_days <- config$analysis$window$days
  interval_minutes <- config$analysis$window$interval_minutes
  expected_records <- window_days * 24 * 60 / interval_minutes

  anchor_table <- if (inherits(anchors, "arrow_dplyr_query")) {
    anchors
  } else {
    arrow::arrow_table(anchors)
  }
  windowed <- dataset |>
    dplyr::inner_join(anchor_table, by = "patient_id") |>
    dplyr::filter(
      timestamp >= window_start,
      timestamp < window_end,
      !is.na(glucose_mg_dl)
    ) |>
    dplyr::mutate(day = as.Date(timestamp))

  metrics <- windowed |>
    dplyr::group_by(patient_id) |>
    dplyr::summarise(
      n_records = dplyr::n(),
      active_days = dplyr::n_distinct(day),
      analysis_window_start = min(window_start),
      analysis_window_end = max(window_end),
      mean_glucose = mean(glucose_mg_dl),
      median_glucose = median(glucose_mg_dl),
      sd_glucose = stats::sd(glucose_mg_dl),
      n_tir_70_180 = sum(dplyr::if_else(
        glucose_mg_dl >= ranges$target_lower_inclusive &
          glucose_mg_dl <= ranges$target_upper_inclusive,
        1L, 0L
      )),
      n_titr_70_140 = sum(dplyr::if_else(
        glucose_mg_dl >= ranges$tight_lower_inclusive &
          glucose_mg_dl <= ranges$tight_upper_inclusive,
        1L, 0L
      )),
      n_tbr_70 = sum(dplyr::if_else(
        glucose_mg_dl < ranges$low_upper_exclusive,
        1L, 0L
      )),
      n_tbr_54 = sum(dplyr::if_else(
        glucose_mg_dl < ranges$very_low_upper_exclusive,
        1L, 0L
      )),
      n_tar_180 = sum(dplyr::if_else(
        glucose_mg_dl > ranges$high_lower_exclusive,
        1L, 0L
      )),
      n_tar_250 = sum(dplyr::if_else(
        glucose_mg_dl > ranges$very_high_lower_exclusive,
        1L, 0L
      )),
      .groups = "drop"
    ) |>
    dplyr::collect() |>
    dplyr::mutate(
      dataset = dataset_label,
      data_version = dataset_label,
      estimand_id = metric_parameters$primary_estimand_id,
      expected_interval_minutes = as.numeric(interval_minutes),
      maximum_gap_minutes = NA_real_,
      represented_minutes = NA_real_,
      n_contributing_values = n_records,
      metric_configuration_version = metric_parameters$registry_version,
      clinical_population_profile_id =
        metric_parameters$primary_population_profile_id,
      coverage_measure_id = "expected_reading_count_ratio",
      record_coverage_pct = 100 * n_records / expected_records,
      cv_pct = dplyr::if_else(
        mean_glucose > 0,
        100 * sd_glucose / mean_glucose,
        NA_real_
      ),
      gmi = metric_parameters$gmi_intercept +
        metric_parameters$gmi_slope * mean_glucose,
      tir_70_180_pct = 100 * n_tir_70_180 / n_records,
      titr_70_140_pct = 100 * n_titr_70_140 / n_records,
      tbr_70_pct = 100 * n_tbr_70 / n_records,
      tbr_54_pct = 100 * n_tbr_54 / n_records,
      tar_180_pct = 100 * n_tar_180 / n_records,
      tar_250_pct = 100 * n_tar_250 / n_records
    ) |>
    dplyr::select(
      patient_id,
      dataset,
      dplyr::all_of(metric_provenance_column_names()),
      dplyr::all_of(metric_column_names())
    )

  metrics
}

empty_hypoglycemia_event_table <- function() {
  data.frame(
    event_id = integer(),
    event_start = as.POSIXct(character(), tz = "UTC"),
    onset_confirmed_at = as.POSIXct(character(), tz = "UTC"),
    event_end = as.POSIXct(character(), tz = "UTC"),
    recovery_confirmed_at = as.POSIXct(character(), tz = "UTC"),
    threshold_mg_dl = double(),
    recovery_threshold_mg_dl = double(),
    onset_support_minutes = double(),
    observed_event_span_minutes = double(),
    n_observed_readings = integer(),
    nadir_mg_dl = double(),
    left_censored = logical(),
    right_censored = logical(),
    left_censor_reason = character(),
    right_censor_reason = character(),
    stringsAsFactors = FALSE
  )
}

first_qualifying_supported_run <- function(
    condition,
    timestamp,
    start_index,
    minimum_support_minutes,
    expected_interval_minutes) {
  n <- length(condition)
  if (start_index > n) return(NULL)
  condition <- condition[start_index:n]
  timestamp <- timestamp[start_index:n]
  condition[is.na(condition)] <- FALSE
  runs <- rle(condition)
  run_ends <- cumsum(runs$lengths)
  run_starts <- run_ends - runs$lengths + 1L
  candidates <- which(runs$values)
  if (!length(candidates)) return(NULL)
  for (selected in candidates) {
    local_start <- run_starts[[selected]]
    local_end <- run_ends[[selected]]
    run_time <- timestamp[local_start:local_end]
    bounded_intervals <- if (length(run_time) > 1L) {
      pmin(
        as.numeric(diff(run_time), units = "mins"),
        expected_interval_minutes
      )
    } else {
      numeric()
    }
    # Re-express support so the final reading, rather than the first, receives
    # the expected-interval tail. For k readings this is the bounded support
    # between readings plus one expected interval.
    support_by_reading <- c(
      expected_interval_minutes,
      if (length(bounded_intervals)) {
        cumsum(bounded_intervals) + expected_interval_minutes
      } else {
        numeric()
      }
    )
    confirmed <- which(support_by_reading >= minimum_support_minutes)
    if (!length(confirmed)) next
    confirm_local <- local_start + confirmed[[1]] - 1L
    return(list(
      start = start_index + local_start - 1L,
      end = start_index + local_end - 1L,
      confirm = start_index + confirm_local - 1L,
      length = runs$lengths[[selected]],
      support = support_by_reading[[confirmed[[1]]]]
    ))
  }
  NULL
}

detect_governed_hypoglycemia_events <- function(
    timestamp,
    glucose,
    event_definition,
    episode_config) {
  expected_interval_minutes <- as.numeric(
    episode_config$expected_interval_minutes
  )
  maximum_gap_minutes <- as.numeric(episode_config$maximum_gap_minutes)
  minimum_event_duration_minutes <- as.numeric(
    event_definition$onset$minimum_duration_minutes
  )
  minimum_recovery_duration_minutes <- as.numeric(
    event_definition$recovery$minimum_duration_minutes
  )
  threshold <- as.numeric(event_definition$onset$threshold_mg_dl)
  recovery_threshold <- as.numeric(
    event_definition$recovery$threshold_mg_dl
  )
  numeric_parameters <- c(
    expected_interval_minutes,
    maximum_gap_minutes,
    minimum_event_duration_minutes,
    minimum_recovery_duration_minutes,
    threshold,
    recovery_threshold
  )
  if (any(!is.finite(numeric_parameters)) ||
      any(numeric_parameters[c(1L, 2L, 3L, 4L)] <= 0)) {
    stop("Hypoglycemia-event parameters must be finite and positive.", call. = FALSE)
  }
  if (!identical(
    event_definition$onset$duration_support,
    "bounded_expected_sampling_interval_support"
  ) || !identical(event_definition$gaps$interpolation, "none") ||
      !identical(event_definition$duplicate_timestamp_policy, "stop")) {
    stop("Unsupported hypoglycemia-event operationalization.", call. = FALSE)
  }

  keep <- !is.na(timestamp) & !is.na(glucose) & is.finite(glucose)
  if (!any(keep)) return(empty_hypoglycemia_event_table())
  data <- data.frame(
    timestamp = as.POSIXct(timestamp[keep], tz = "UTC"),
    glucose = as.numeric(glucose[keep]),
    stringsAsFactors = FALSE
  )
  data <- data[order(data$timestamp), , drop = FALSE]
  gaps <- as.numeric(diff(data$timestamp), units = "mins")
  if (any(!is.finite(gaps)) || any(gaps <= 0)) {
    stop(
      "Hypoglycemia-event calculation requires strictly increasing unique timestamps.",
      call. = FALSE
    )
  }

  segment_id <- cumsum(c(TRUE, gaps > maximum_gap_minutes))
  segment_values <- unique(segment_id)
  event_rows <- list()
  event_counter <- 0L

  for (segment_position in seq_along(segment_values)) {
    segment <- data[segment_id == segment_values[[segment_position]], , drop = FALSE]
    n_segment <- nrow(segment)
    cursor <- 1L
    repeat {
      onset <- first_qualifying_supported_run(
        segment$glucose < threshold,
        segment$timestamp,
        cursor,
        minimum_event_duration_minutes,
        expected_interval_minutes
      )
      if (is.null(onset)) break

      recovery <- first_qualifying_supported_run(
        segment$glucose >= recovery_threshold,
        segment$timestamp,
        onset$confirm + 1L,
        minimum_recovery_duration_minutes,
        expected_interval_minutes
      )
      recovered <- !is.null(recovery)
      event_last_index <- if (recovered) recovery$start - 1L else n_segment
      event_values <- segment$glucose[onset$start:event_last_index]
      event_end <- if (recovered) {
        segment$timestamp[[recovery$start]]
      } else {
        as.POSIXct(NA, tz = "UTC")
      }
      recovery_confirmed_at <- if (recovered) {
        segment$timestamp[[recovery$confirm]]
      } else {
        as.POSIXct(NA, tz = "UTC")
      }
      left_censored <- onset$start == 1L
      right_censored <- !recovered
      left_reason <- if (!left_censored) {
        NA_character_
      } else if (segment_position == 1L) {
        "analysis_start"
      } else {
        "gap"
      }
      right_reason <- if (!right_censored) {
        NA_character_
      } else if (segment_position == length(segment_values)) {
        "analysis_end"
      } else {
        "gap"
      }
      observed_span <- if (recovered) {
        as.numeric(difftime(
          event_end,
          segment$timestamp[[onset$start]],
          units = "mins"
        ))
      } else {
        as.numeric(difftime(
          segment$timestamp[[n_segment]],
          segment$timestamp[[onset$start]],
          units = "mins"
        )) + expected_interval_minutes
      }

      event_counter <- event_counter + 1L
      event_rows[[event_counter]] <- data.frame(
        event_id = event_counter,
        event_start = segment$timestamp[[onset$start]],
        onset_confirmed_at = segment$timestamp[[onset$confirm]],
        event_end = event_end,
        recovery_confirmed_at = recovery_confirmed_at,
        threshold_mg_dl = threshold,
        recovery_threshold_mg_dl = recovery_threshold,
        onset_support_minutes = onset$support,
        observed_event_span_minutes = observed_span,
        n_observed_readings = length(event_values),
        nadir_mg_dl = min(event_values),
        left_censored = left_censored,
        right_censored = right_censored,
        left_censor_reason = left_reason,
        right_censor_reason = right_reason,
        stringsAsFactors = FALSE
      )

      if (!recovered) break
      cursor <- recovery$confirm + 1L
      if (cursor > n_segment) break
    }
  }

  if (!length(event_rows)) return(empty_hypoglycemia_event_table())
  dplyr::bind_rows(event_rows)
}

count_governed_hypoglycemia_events <- function(
    timestamp,
    glucose,
    event_definition,
    episode_config) {
  as.integer(nrow(detect_governed_hypoglycemia_events(
    timestamp,
    glucose,
    event_definition,
    episode_config
  )))
}

compute_patient_metrics_data_frame <- function(
    data,
    config,
    include_episodes = TRUE,
    dataset_label = "dataset") {
  metric_parameters <- metric_registry_parameters(config)
  ranges <- metric_parameters$ranges
  episode_config <- config$analysis$episodes
  interval_minutes <- config$analysis$window$interval_minutes
  window_days <- config$analysis$window$days
  expected_records <- window_days * 24 * 60 / interval_minutes

  data <- data |>
    dplyr::filter(
      !is.na(patient_id),
      !is.na(timestamp),
      !is.na(glucose_mg_dl)
    ) |>
    dplyr::arrange(patient_id, timestamp)

  metrics <- data |>
    dplyr::group_by(patient_id) |>
    dplyr::summarise(
      n_records = dplyr::n(),
      active_days = dplyr::n_distinct(as.Date(timestamp)),
      analysis_window_start = min(timestamp),
      analysis_window_end = max(timestamp) +
        as.difftime(interval_minutes, units = "mins"),
      mean_glucose = mean(glucose_mg_dl),
      median_glucose = stats::median(glucose_mg_dl),
      sd_glucose = stats::sd(glucose_mg_dl),
      n_tir_70_180 = sum(
        glucose_mg_dl >= ranges$target_lower_inclusive &
          glucose_mg_dl <= ranges$target_upper_inclusive
      ),
      n_titr_70_140 = sum(
        glucose_mg_dl >= ranges$tight_lower_inclusive &
          glucose_mg_dl <= ranges$tight_upper_inclusive
      ),
      n_tbr_70 = sum(glucose_mg_dl < ranges$low_upper_exclusive),
      n_tbr_54 = sum(glucose_mg_dl < ranges$very_low_upper_exclusive),
      n_tar_180 = sum(glucose_mg_dl > ranges$high_lower_exclusive),
      n_tar_250 = sum(glucose_mg_dl > ranges$very_high_lower_exclusive),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      data_version = dataset_label,
      estimand_id = metric_parameters$primary_estimand_id,
      expected_interval_minutes = as.numeric(interval_minutes),
      maximum_gap_minutes = NA_real_,
      represented_minutes = NA_real_,
      n_contributing_values = n_records,
      metric_configuration_version = metric_parameters$registry_version,
      clinical_population_profile_id =
        metric_parameters$primary_population_profile_id,
      coverage_measure_id = "expected_reading_count_ratio",
      record_coverage_pct = 100 * n_records / expected_records,
      cv_pct = dplyr::if_else(
        mean_glucose > 0,
        100 * sd_glucose / mean_glucose,
        NA_real_
      ),
      gmi = metric_parameters$gmi_intercept +
        metric_parameters$gmi_slope * mean_glucose,
      tir_70_180_pct = 100 * n_tir_70_180 / n_records,
      titr_70_140_pct = 100 * n_titr_70_140 / n_records,
      tbr_70_pct = 100 * n_tbr_70 / n_records,
      tbr_54_pct = 100 * n_tbr_54 / n_records,
      tar_180_pct = 100 * n_tar_180 / n_records,
      tar_250_pct = 100 * n_tar_250 / n_records
    )

  if (include_episodes) {
    registry <- clinical_metric_registry(config)
    hypo70_definition <- clinical_event_definition(
      registry,
      clinical_metric_definition(
        registry,
        "hypo70_episodes"
      )$calculation$event_definition_id
    )
    hypo54_definition <- clinical_event_definition(
      registry,
      clinical_metric_definition(
        registry,
        "hypo54_episodes"
      )$calculation$event_definition_id
    )
    episodes <- data |>
      dplyr::group_by(patient_id) |>
      dplyr::group_modify(function(.x, .y) {
        data.frame(
          hypo70_episodes = count_governed_hypoglycemia_events(
            .x$timestamp,
            .x$glucose_mg_dl,
            hypo70_definition,
            episode_config
          ),
          hypo54_episodes = count_governed_hypoglycemia_events(
            .x$timestamp,
            .x$glucose_mg_dl,
            hypo54_definition,
            episode_config
          )
        )
      }) |>
      dplyr::ungroup()
    metrics <- dplyr::left_join(metrics, episodes, by = "patient_id")
  }

  metrics |>
    dplyr::select(
      patient_id,
      dplyr::all_of(metric_provenance_column_names()),
      dplyr::all_of(metric_column_names()),
      dplyr::any_of(c("hypo70_episodes", "hypo54_episodes"))
    )
}

validate_patient_pairing_policy <- function(config) {
  policy <- config$analysis$pairing
  required <- c(
    "population_source",
    "analysis_population",
    "raw_only_policy",
    "cleaned_only_policy",
    "missing_metric_imputation"
  )
  if (!is.list(policy)) {
    stop("analysis.pairing must be a named list.", call. = FALSE)
  }
  missing <- setdiff(required, names(policy))
  if (length(missing)) {
    stop(
      "analysis.pairing is missing: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  expected <- list(
    population_source = "raw_anchored",
    analysis_population = "paired_computable_metrics",
    raw_only_policy = "retain_in_flow_exclude_from_metric_delta",
    cleaned_only_policy = "stop_for_lineage_review",
    missing_metric_imputation = "none"
  )
  for (field in names(expected)) {
    if (!identical(as.character(policy[[field]]), expected[[field]])) {
      stop(
        "Unsupported analysis.pairing.", field, ": ",
        as.character(policy[[field]]),
        call. = FALSE
      )
    }
  }
  invisible(policy)
}

validate_patient_pairing_contract <- function(config, contract) {
  policy <- validate_patient_pairing_policy(config)
  validate_data_contract(contract)
  declared <- contract$layers$patient_metrics$pairing_contract
  fields <- c(
    "population_source",
    "analysis_population",
    "raw_only_policy",
    "cleaned_only_policy",
    "missing_metric_imputation"
  )
  mismatch <- fields[!vapply(fields, function(field) {
    identical(as.character(policy[[field]]), as.character(declared[[field]]))
  }, logical(1))]
  if (length(mismatch)) {
    stop(
      "Patient-pairing configuration and data contract differ for: ",
      paste(mismatch, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

make_metric_changes <- function(raw_metrics, cleaned_metrics) {
  joined <- dplyr::full_join(
    raw_metrics |>
      dplyr::select(patient_id, dplyr::all_of(metric_column_names())),
    cleaned_metrics |>
      dplyr::select(patient_id, dplyr::all_of(metric_column_names())),
    by = "patient_id",
    suffix = c("_raw", "_cleaned")
  ) |>
    dplyr::mutate(
      raw_metric_available = !is.na(.data$n_records_raw),
      cleaned_metric_available = !is.na(.data$n_records_cleaned),
      pair_status = dplyr::case_when(
        .data$raw_metric_available & .data$cleaned_metric_available ~ "paired",
        .data$raw_metric_available & !.data$cleaned_metric_available ~ "raw_only",
        !.data$raw_metric_available & .data$cleaned_metric_available ~ "cleaned_only",
        TRUE ~ "neither"
      )
  )

  available <- metric_column_names()
  available <- available[
    paste0(available, "_raw") %in% names(joined) &
      paste0(available, "_cleaned") %in% names(joined)
  ]

  long_rows <- lapply(available, function(metric) {
    raw_value <- joined[[paste0(metric, "_raw")]]
    cleaned_value <- joined[[paste0(metric, "_cleaned")]]
    data.frame(
      patient_id = joined$patient_id,
      pair_status = joined$pair_status,
      raw_metric_available = joined$raw_metric_available,
      cleaned_metric_available = joined$cleaned_metric_available,
      metric = metric,
      raw = raw_value,
      cleaned = cleaned_value,
      delta = cleaned_value - raw_value,
      absolute_delta = abs(cleaned_value - raw_value),
      relative_delta_pct = ifelse(
        !is.na(raw_value) & raw_value != 0,
        100 * (cleaned_value - raw_value) / raw_value,
        NA_real_
      ),
      stringsAsFactors = FALSE
    )
  })

  list(
    wide = joined,
    long = dplyr::bind_rows(long_rows)
  )
}

validate_patient_pairing_integrity <- function(metric_wide, config) {
  validate_patient_pairing_policy(config)
  required <- c(
    "patient_id",
    "raw_metric_available",
    "cleaned_metric_available",
    "pair_status"
  )
  missing <- setdiff(required, names(metric_wide))
  if (length(missing)) {
    stop(
      "Patient pairing table is missing: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  if (anyDuplicated(metric_wide$patient_id)) {
    stop("Patient pairing table must contain one row per participant.", call. = FALSE)
  }
  cleaned_only <- sum(metric_wide$pair_status == "cleaned_only", na.rm = TRUE)
  if (cleaned_only > 0L) {
    stop(
      cleaned_only,
      " participant(s) have computable cleaned metrics but no computable raw metrics; ",
      "stop for raw/cleaned lineage review.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

summarise_patient_analysis_flow <- function(
    anchors,
    raw_metrics,
    cleaned_metrics,
    metric_wide) {
  anchor_values <- if (inherits(anchors, "arrow_dplyr_query")) {
    dplyr::collect(anchors)
  } else {
    as.data.frame(anchors, stringsAsFactors = FALSE)
  }
  anchor_ids <- unique(as.character(anchor_values$patient_id))
  anchor_ids <- anchor_ids[!is.na(anchor_ids) & nzchar(anchor_ids)]
  raw_ids <- unique(as.character(raw_metrics$patient_id))
  cleaned_ids <- unique(as.character(cleaned_metrics$patient_id))
  paired_ids <- metric_wide$patient_id[metric_wide$pair_status == "paired"]
  raw_only_ids <- metric_wide$patient_id[metric_wide$pair_status == "raw_only"]
  cleaned_only_ids <- metric_wide$patient_id[
    metric_wide$pair_status == "cleaned_only"
  ]
  n_anchor <- length(anchor_ids)
  make_row <- function(
      stage,
      description,
      ids,
      raw_records = NA_real_,
      cleaned_records = NA_real_) {
    count <- length(unique(ids[!is.na(ids) & nzchar(ids)]))
    data.frame(
      stage = stage,
      description = description,
      participant_count = count,
      anchor_population_count = n_anchor,
      participant_proportion = if (n_anchor > 0L) count / n_anchor else NA_real_,
      raw_contributing_record_count = raw_records,
      cleaned_contributing_record_count = cleaned_records,
      stringsAsFactors = FALSE
    )
  }
  raw_paired_records <- sum(
    raw_metrics$n_records[raw_metrics$patient_id %in% paired_ids],
    na.rm = TRUE
  )
  cleaned_paired_records <- sum(
    cleaned_metrics$n_records[cleaned_metrics$patient_id %in% paired_ids],
    na.rm = TRUE
  )
  dplyr::bind_rows(
    make_row(
      "raw_anchored_population",
      "Participants with a valid identifier and timestamp in the raw layer",
      anchor_ids
    ),
    make_row(
      "raw_metric_computable",
      "Participants with at least one contributing raw glucose value",
      raw_ids,
      raw_records = sum(raw_metrics$n_records, na.rm = TRUE)
    ),
    make_row(
      "cleaned_metric_computable",
      "Participants with at least one contributing cleaned glucose value inside the raw-anchored window",
      cleaned_ids,
      cleaned_records = sum(cleaned_metrics$n_records, na.rm = TRUE)
    ),
    make_row(
      "paired_metric_computable",
      "Participants with computable metrics in both data versions",
      paired_ids,
      raw_records = raw_paired_records,
      cleaned_records = cleaned_paired_records
    ),
    make_row(
      "raw_only_metric_computable",
      "Participants retained in flow but excluded from deltas because cleaned metrics are unavailable",
      raw_only_ids,
      raw_records = sum(
        raw_metrics$n_records[raw_metrics$patient_id %in% raw_only_ids],
        na.rm = TRUE
      )
    ),
    make_row(
      "cleaned_only_metric_computable",
      "Lineage-integrity failure: cleaned metrics available without raw metrics",
      cleaned_only_ids,
      cleaned_records = sum(
        cleaned_metrics$n_records[
          cleaned_metrics$patient_id %in% cleaned_only_ids
        ],
        na.rm = TRUE
      )
    )
  )
}

crossing_status <- function(raw, cleaned, threshold, lower_is_better = FALSE) {
  if (lower_is_better) {
    dplyr::case_when(
      raw > threshold & cleaned <= threshold ~ "improved",
      raw <= threshold & cleaned > threshold ~ "worsened",
      TRUE ~ "none"
    )
  } else {
    dplyr::case_when(
      raw < threshold & cleaned >= threshold ~ "improved",
      raw >= threshold & cleaned < threshold ~ "worsened",
      TRUE ~ "none"
    )
  }
}

derive_clinical_impact <- function(metric_wide, config) {
  thresholds <- config$clinical_impact
  registry <- clinical_metric_registry(config)
  target_ids <- thresholds$threshold_crossing_target_ids
  tir_target <- clinical_target_definition(registry, target_ids$tir_pct)
  cv_target <- clinical_target_definition(registry, target_ids$cv_pct)
  tbr70_target <- clinical_target_definition(registry, target_ids$tbr70_pct)
  tbr54_target <- clinical_target_definition(registry, target_ids$tbr54_pct)

  impact <- metric_wide |>
    dplyr::mutate(
      delta_n_records = n_records_cleaned - n_records_raw,
      delta_active_days = active_days_cleaned - active_days_raw,
      delta_record_coverage_pp =
        record_coverage_pct_cleaned - record_coverage_pct_raw,
      delta_mean_glucose_mg_dl = mean_glucose_cleaned - mean_glucose_raw,
      delta_median_glucose_mg_dl = median_glucose_cleaned - median_glucose_raw,
      delta_sd_glucose_mg_dl = sd_glucose_cleaned - sd_glucose_raw,
      delta_cv_pp = cv_pct_cleaned - cv_pct_raw,
      delta_gmi = gmi_cleaned - gmi_raw,
      delta_tir_pp = tir_70_180_pct_cleaned - tir_70_180_pct_raw,
      delta_titr_pp = titr_70_140_pct_cleaned - titr_70_140_pct_raw,
      delta_tbr70_pp = tbr_70_pct_cleaned - tbr_70_pct_raw,
      delta_tbr54_pp = tbr_54_pct_cleaned - tbr_54_pct_raw,
      delta_tar180_pp = tar_180_pct_cleaned - tar_180_pct_raw,
      delta_tar250_pp = tar_250_pct_cleaned - tar_250_pct_raw,
      tir_change_ge_1pp = abs(delta_tir_pp) >= thresholds$tir_absolute_change_pp[[1]],
      tir_change_ge_5pp = abs(delta_tir_pp) >= thresholds$tir_absolute_change_pp[[2]],
      tbr70_change_ge_0_5pp =
        abs(delta_tbr70_pp) >= thresholds$tbr70_absolute_change_pp[[1]],
      tbr70_change_ge_1pp =
        abs(delta_tbr70_pp) >= thresholds$tbr70_absolute_change_pp[[2]],
      tbr54_change_ge_0_25pp =
        abs(delta_tbr54_pp) >= thresholds$tbr54_absolute_change_pp[[1]],
      tbr54_change_ge_0_5pp =
        abs(delta_tbr54_pp) >= thresholds$tbr54_absolute_change_pp[[2]],
      gmi_change_ge_0_3 = abs(delta_gmi) >= thresholds$gmi_absolute_change[[1]],
      mean_glucose_change_ge_5 =
        abs(delta_mean_glucose_mg_dl) >=
        thresholds$mean_glucose_absolute_change_mg_dl[[1]],
      mean_glucose_change_ge_10 =
        abs(delta_mean_glucose_mg_dl) >=
        thresholds$mean_glucose_absolute_change_mg_dl[[2]],
      tir70_crossing = crossing_status_for_target(
        tir_70_180_pct_raw,
        tir_70_180_pct_cleaned,
        tir_target
      ),
      cv36_crossing = crossing_status_for_target(
        cv_pct_raw,
        cv_pct_cleaned,
        cv_target
      ),
      tbr70_target_crossing = crossing_status_for_target(
        tbr_70_pct_raw,
        tbr_70_pct_cleaned,
        tbr70_target
      ),
      tbr54_target_crossing = crossing_status_for_target(
        tbr_54_pct_raw,
        tbr_54_pct_cleaned,
        tbr54_target
      ),
      any_consensus_crossing =
        tir70_crossing != "none" |
        cv36_crossing != "none" |
        tbr70_target_crossing != "none" |
        tbr54_target_crossing != "none",
      any_prespecified_large_change =
        tir_change_ge_5pp |
        tbr70_change_ge_1pp |
        tbr54_change_ge_0_5pp |
        gmi_change_ge_0_3 |
        mean_glucose_change_ge_10
    )

  impact
}

bootstrap_mean_ci <- function(
    values,
    replicates = 1000L,
    confidence_level = 0.95,
    seed = 1L) {
  values <- values[is.finite(values)]
  if (!length(values)) {
    return(c(lower = NA_real_, upper = NA_real_))
  }
  set.seed(seed)
  estimates <- replicate(
    replicates,
    mean(sample(values, length(values), replace = TRUE))
  )
  alpha <- (1 - confidence_level) / 2
  stats::quantile(
    estimates,
    probs = c(alpha, 1 - alpha),
    names = FALSE,
    na.rm = TRUE
  ) |>
    stats::setNames(c("lower", "upper"))
}

summarise_metric_changes <- function(metric_changes, config) {
  bootstrap <- config$analysis$bootstrap
  seed <- config$project$random_seed
  split_metrics <- split(metric_changes, metric_changes$metric)

  rows <- lapply(seq_along(split_metrics), function(i) {
    data <- split_metrics[[i]]
    paired <- stats::complete.cases(data$raw, data$cleaned)
    paired_delta <- data$delta[paired]
    finite_delta <- paired_delta[is.finite(paired_delta)]
    ci <- bootstrap_mean_ci(
      finite_delta,
      replicates = bootstrap$replicates,
      confidence_level = bootstrap$confidence_level,
      seed = seed + i
    )
    mean_or_na <- function(x) {
      x <- x[is.finite(x)]
      if (length(x)) mean(x) else NA_real_
    }
    median_or_na <- function(x) {
      x <- x[is.finite(x)]
      if (length(x)) stats::median(x) else NA_real_
    }
    quantile_or_na <- function(x, probability) {
      x <- x[is.finite(x)]
      if (length(x)) {
        unname(stats::quantile(x, probability, na.rm = TRUE))
      } else NA_real_
    }
    data.frame(
      metric = unique(data$metric),
      n_patients = sum(paired),
      raw_available_n = sum(!is.na(data$raw)),
      cleaned_available_n = sum(!is.na(data$cleaned)),
      raw_only_n = sum(!is.na(data$raw) & is.na(data$cleaned)),
      cleaned_only_n = sum(is.na(data$raw) & !is.na(data$cleaned)),
      raw_mean = mean_or_na(data$raw[paired]),
      cleaned_mean = mean_or_na(data$cleaned[paired]),
      mean_delta = mean_or_na(finite_delta),
      mean_delta_ci_lower = unname(ci["lower"]),
      mean_delta_ci_upper = unname(ci["upper"]),
      median_delta = median_or_na(finite_delta),
      delta_q1 = quantile_or_na(finite_delta, 0.25),
      delta_q3 = quantile_or_na(finite_delta, 0.75),
      delta_p05 = quantile_or_na(finite_delta, 0.05),
      delta_p95 = quantile_or_na(finite_delta, 0.95),
      mean_absolute_delta = mean_or_na(abs(finite_delta)),
      stringsAsFactors = FALSE
    )
  })
  dplyr::bind_rows(rows)
}

wilson_interval <- function(successes, total, confidence_level = 0.95) {
  if (total <= 0) {
    return(c(lower = NA_real_, upper = NA_real_))
  }
  z <- stats::qnorm(1 - (1 - confidence_level) / 2)
  p <- successes / total
  denominator <- 1 + z^2 / total
  center <- (p + z^2 / (2 * total)) / denominator
  half <- z * sqrt((p * (1 - p) + z^2 / (4 * total)) / total) / denominator
  c(lower = max(0, center - half), upper = min(1, center + half))
}

summarise_clinical_flags <- function(impact, confidence_level = 0.95) {
  logical_columns <- intersect(
    c(
      "tir_change_ge_1pp",
      "tir_change_ge_5pp",
      "tbr70_change_ge_0_5pp",
      "tbr70_change_ge_1pp",
      "tbr54_change_ge_0_25pp",
      "tbr54_change_ge_0_5pp",
      "gmi_change_ge_0_3",
      "mean_glucose_change_ge_5",
      "mean_glucose_change_ge_10",
      "any_consensus_crossing",
      "any_prespecified_large_change"
    ),
    names(impact)
  )
  crossing_columns <- c(
    "tir70_crossing",
    "cv36_crossing",
    "tbr70_target_crossing",
    "tbr54_target_crossing"
  )

  logical_rows <- lapply(logical_columns, function(column) {
    valid <- !is.na(impact[[column]])
    total <- sum(valid)
    successes <- sum(impact[[column]][valid])
    ci <- wilson_interval(successes, total, confidence_level)
    data.frame(
      outcome = column,
      level = "true",
      count = successes,
      total = total,
      proportion = if (total > 0) successes / total else NA_real_,
      ci_lower = unname(ci["lower"]),
      ci_upper = unname(ci["upper"]),
      stringsAsFactors = FALSE
    )
  })

  crossing_rows <- lapply(crossing_columns, function(column) {
    values <- impact[[column]]
    levels <- c("improved", "worsened", "none")
    dplyr::bind_rows(lapply(levels, function(level) {
      valid <- !is.na(values)
      total <- sum(valid)
      successes <- sum(values[valid] == level)
      ci <- wilson_interval(successes, total, confidence_level)
      data.frame(
        outcome = column,
        level = level,
        count = successes,
        total = total,
        proportion = if (total > 0) successes / total else NA_real_,
        ci_lower = unname(ci["lower"]),
        ci_upper = unname(ci["upper"]),
        stringsAsFactors = FALSE
      )
    }))
  })

  dplyr::bind_rows(c(logical_rows, crossing_rows))
}

load_issue_profile <- function(config) {
  spec <- config$datasets$comparison$issues
  if (is.null(spec$path) || is.na(spec$path) || !nzchar(spec$path)) {
    return(NULL)
  }
  path <- resolve_config_path(spec$path, config$.config_path, must_work = TRUE)
  dataset <- arrow::open_dataset(
    parquet_sources(path),
    format = spec$format %||% "parquet"
  )
  patient_col <- rlang::sym(spec$columns$patient_id)

  if ("proportion_removed" %in% names(spec$columns) &&
      spec$columns$proportion_removed %in% names(dataset$schema)) {
    proportion_col <- rlang::sym(spec$columns$proportion_removed)
    profile <- dataset |>
      dplyr::transmute(
        patient_id = as.character(!!patient_col),
        proportion_removed = as.numeric(!!proportion_col)
      ) |>
      dplyr::collect()
    profile <- profile |>
      dplyr::filter(
        !is.na(.data$patient_id),
        nzchar(.data$patient_id)
      ) |>
      as.data.frame(stringsAsFactors = FALSE)
    if (anyDuplicated(profile$patient_id)) {
      stop(
        paste(
          "The issue-burden input must contain one participant-level",
          "proportion_removed value per patient. Duplicate patient rows could",
          "multiply the clinical-impact join; aggregate and validate the issue",
          "profile upstream before running."
        ),
        call. = FALSE
      )
    }
    invalid <- !is.na(profile$proportion_removed) &
      (!is.finite(profile$proportion_removed) |
        profile$proportion_removed < 0 |
        profile$proportion_removed > 1)
    if (any(invalid)) {
      stop(
        "Issue-profile proportion_removed must be between 0 and 1.",
        call. = FALSE
      )
    }
    return(profile)
  }
  NULL
}

summarise_issue_relationships <- function(impact, issue_profile) {
  if (is.null(issue_profile)) {
    return(NULL)
  }
  joined <- dplyr::inner_join(impact, issue_profile, by = "patient_id")
  if (nrow(joined) > nrow(impact) || anyDuplicated(joined$patient_id)) {
    stop(
      "Issue-burden join changed the participant grain.",
      call. = FALSE
    )
  }
  metrics <- c(
    "delta_tir_pp", "delta_tbr70_pp", "delta_tbr54_pp",
    "delta_cv_pp", "delta_gmi", "delta_mean_glucose_mg_dl"
  )
  dplyr::bind_rows(lapply(metrics, function(metric) {
    data.frame(
      metric = metric,
      n_patients = sum(stats::complete.cases(
        joined[[metric]],
        joined$proportion_removed
      )),
      spearman_rho = suppressWarnings(stats::cor(
        abs(joined[[metric]]),
        joined$proportion_removed,
        method = "spearman",
        use = "complete.obs"
      )),
      stringsAsFactors = FALSE
    )
  }))
}

timestamped_run_directory <- function(base_directory, prefix = "run") {
  run_id <- paste0(
    prefix,
    "-",
    format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
  )
  output_directory <- file.path(base_directory, run_id)
  dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
  list(run_id = run_id, output_directory = output_directory)
}

write_patient_impact_outputs <- function(
    config,
    checklist,
    raw_metrics,
    cleaned_metrics,
    metric_changes,
    impact,
    metric_summary,
    threshold_summary,
    cohort_flow = NULL,
    issue_relationships = NULL) {
  base_directory <- resolve_config_path(
    config$outputs$patient_impact_dir,
    config$.config_path,
    must_work = FALSE
  )
  run <- timestamped_run_directory(base_directory, "patient-impact")
  compression <- config$outputs$compression %||% "zstd"

  arrow::write_parquet(
    raw_metrics,
    file.path(run$output_directory, "patient_metrics_raw.parquet"),
    compression = compression
  )
  arrow::write_parquet(
    cleaned_metrics,
    file.path(run$output_directory, "patient_metrics_cleaned.parquet"),
    compression = compression
  )
  arrow::write_parquet(
    metric_changes,
    file.path(run$output_directory, "patient_metric_changes.parquet"),
    compression = compression
  )
  arrow::write_parquet(
    impact,
    file.path(run$output_directory, "patient_clinical_impact.parquet"),
    compression = compression
  )
  utils::write.csv(
    metric_summary,
    file.path(run$output_directory, "cohort_metric_summary.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    threshold_summary,
    file.path(run$output_directory, "clinical_threshold_summary.csv"),
    row.names = FALSE
  )
  if (!is.null(cohort_flow)) {
    utils::write.csv(
      cohort_flow,
      file.path(run$output_directory, "cohort_flow_summary.csv"),
      row.names = FALSE
    )
  }
  if (!is.null(issue_relationships)) {
    utils::write.csv(
      issue_relationships,
      file.path(run$output_directory, "issue_burden_relationships.csv"),
      row.names = FALSE
    )
  }

  checklist_path <- resolve_config_path(
    config$project$checklist_path,
    config$.config_path,
    must_work = TRUE
  )
  contract_path <- resolve_config_path(
    config$project$data_contract_path,
    config$.config_path,
    must_work = TRUE
  )
  metric_registry_manifest <- clinical_metric_manifest(config)
  workflow_path <- file.path(
    config$.analysis_root,
    "R",
    "cgm_workflow.R"
  )
  impact_pair_status <- if ("pair_status" %in% names(impact)) {
    as.character(impact$pair_status)
  } else {
    rep("unknown", nrow(impact))
  }
  manifest <- list(
    run_id = run$run_id,
    created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    project_version = config$project$version,
    checklist_version = checklist$checklist$version,
    config_path = config$.config_path,
    config_md5 = unname(tools::md5sum(config$.config_path)),
    checklist_path = checklist_path,
    checklist_md5 = unname(tools::md5sum(checklist_path)),
    data_contract_path = contract_path,
    data_contract_md5 = unname(tools::md5sum(contract_path)),
    clinical_metric_registry = metric_registry_manifest,
    workflow_path = workflow_path,
    workflow_md5 = unname(tools::md5sum(workflow_path)),
    raw_path = config$datasets$comparison$raw$path,
    cleaned_path = config$datasets$comparison$cleaned$path,
    issue_path = config$datasets$comparison$issues$path,
    patient_count = nrow(impact),
    paired_patient_count = sum(impact_pair_status == "paired", na.rm = TRUE),
    raw_only_patient_count = sum(
      impact_pair_status == "raw_only",
      na.rm = TRUE
    ),
    cleaned_only_patient_count = sum(
      impact_pair_status == "cleaned_only",
      na.rm = TRUE
    ),
    analysis_window_days = config$analysis$window$days,
    window_anchor_source = config$analysis$window$anchor_source,
    pairing_policy = config$analysis$pairing,
    primary_metric_estimand_id = metric_registry_manifest$primary_estimand_id,
    clinical_population_profile_id =
      metric_registry_manifest$primary_population_profile_id,
    median_method = config$analysis$median_method,
    r_version = R.version.string,
    package_versions = list(
      arrow = as.character(utils::packageVersion("arrow")),
      dplyr = as.character(utils::packageVersion("dplyr")),
      yaml = as.character(utils::packageVersion("yaml"))
    ),
    outputs = sort(list.files(run$output_directory))
  )
  yaml::write_yaml(
    manifest,
    file.path(run$output_directory, "run_manifest.yaml")
  )

  run$output_directory
}

run_patient_impact_analysis <- function(config_path) {
  config <- read_analysis_config(config_path)
  checklist <- read_quality_checklist(config)
  contract <- read_data_contract(config)
  validate_quality_checklist(checklist)
  validate_data_contract(contract)
  validate_patient_pairing_contract(config, contract)
  validate_clinical_metric_alignment(
    clinical_metric_registry(config),
    config,
    contract
  )
  export_checklist_csv(config, checklist)

  raw_dataset <- open_standardized_parquet(
    config$datasets$comparison$raw,
    config$.config_path,
    "raw dataset"
  )
  cleaned_dataset <- open_standardized_parquet(
    config$datasets$comparison$cleaned,
    config$.config_path,
    "cleaned dataset"
  )
  anchors <- compute_raw_anchors(
    raw_dataset,
    config$analysis$window$days
  )
  raw_metrics <- compute_patient_metrics_arrow(
    raw_dataset,
    anchors,
    config,
    "raw"
  )
  cleaned_metrics <- compute_patient_metrics_arrow(
    cleaned_dataset,
    anchors,
    config,
    "cleaned"
  )
  changes <- make_metric_changes(raw_metrics, cleaned_metrics)
  validate_patient_pairing_integrity(changes$wide, config)
  impact <- derive_clinical_impact(changes$wide, config)
  cohort_flow <- summarise_patient_analysis_flow(
    anchors,
    raw_metrics,
    cleaned_metrics,
    changes$wide
  )
  metric_summary <- summarise_metric_changes(changes$long, config)
  threshold_summary <- summarise_clinical_flags(
    impact,
    config$analysis$bootstrap$confidence_level
  )
  issue_profile <- load_issue_profile(config)
  issue_relationships <- summarise_issue_relationships(impact, issue_profile)

  write_patient_impact_outputs(
    config = config,
    checklist = checklist,
    raw_metrics = raw_metrics,
    cleaned_metrics = cleaned_metrics,
    metric_changes = changes$long,
    impact = impact,
    metric_summary = metric_summary,
    threshold_summary = threshold_summary,
    cohort_flow = cohort_flow,
    issue_relationships = issue_relationships
  )
}

read_aireadi_json <- function(
    path,
    low_mapping = 39,
    high_mapping = 401) {
  parsed <- jsonlite::fromJSON(path, simplifyVector = TRUE, flatten = TRUE)
  observations <- parsed$body$cgm
  if (!is.data.frame(observations) || !nrow(observations)) {
    stop("No CGM observations in ", path, call. = FALSE)
  }

  original_value <- as.character(observations$blood_glucose.value)
  numeric_value <- suppressWarnings(as.numeric(original_value))
  censor_type <- dplyr::case_when(
    tolower(original_value) %in% c("low", "lo") ~ "low",
    tolower(original_value) %in% c("high", "hi") ~ "high",
    TRUE ~ "none"
  )
  numeric_value[censor_type == "low"] <- low_mapping
  numeric_value[censor_type == "high"] <- high_mapping

  timestamp_text <-
    observations$effective_time_frame.time_interval.start_date_time
  end_timestamp_text <-
    observations$effective_time_frame.time_interval.end_date_time
  patient_id <- parsed$header$patient_id %||% parsed$header$uuid
  timezone <- parsed$header$timezone %||% NA_character_

  data.frame(
    patient_id = rep(as.character(patient_id), nrow(observations)),
    timestamp = as.POSIXct(
      timestamp_text,
      format = "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    end_timestamp = as.POSIXct(
      end_timestamp_text,
      format = "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    glucose_mg_dl = numeric_value,
    glucose_original = original_value,
    glucose_censor = censor_type,
    glucose_unit = as.character(observations$blood_glucose.unit),
    event_type = as.character(observations$event_type),
    source_device_id = as.character(observations$source_device_id),
    transmitter_id = as.character(observations$transmitter_id),
    transmitter_time = suppressWarnings(
      as.numeric(observations$transmitter_time.value)
    ),
    transmitter_time_unit = as.character(
      observations$transmitter_time.unit
    ),
    source_timezone = rep(as.character(timezone), nrow(observations)),
    source_file = rep(basename(path), nrow(observations)),
    source_record_index = seq_len(nrow(observations)),
    dataset = "AI-READI",
    stringsAsFactors = FALSE
  )
}

convert_aireadi_json_to_parquet <- function(
    config_path,
    batch_size = 100L,
    max_files = Inf,
    output_path = NULL,
    workers = NULL) {
  config <- read_analysis_config(config_path)
  workers <- workers %||% config$outputs$conversion_workers %||% 1L
  workers <- max(1L, as.integer(workers))
  json_root <- resolve_config_path(
    config$datasets$aireadi$json_root,
    config$.config_path,
    must_work = TRUE
  )
  output_path <- output_path %||% resolve_config_path(
    config$datasets$aireadi$parquet_path,
    config$.config_path,
    must_work = FALSE
  )
  files <- sort(list.files(
    json_root,
    pattern = "_DEX[.]json$",
    recursive = TRUE,
    full.names = TRUE
  ))
  if (is.finite(max_files)) {
    files <- utils::head(files, max_files)
  }
  if (!length(files)) {
    stop("No AI-READI CGM JSON files found under ", json_root, call. = FALSE)
  }

  if (dir.exists(output_path) && length(list.files(output_path, all.files = FALSE))) {
    stop(
      "AI-READI Parquet output already exists and is not empty: ",
      output_path,
      ". Choose a new output path to preserve prior results.",
      call. = FALSE
    )
  }
  dir.create(output_path, recursive = TRUE, showWarnings = FALSE)

  low_mapping <- config$analysis$glucose$primary_censor_mapping$low
  high_mapping <- config$analysis$glucose$primary_censor_mapping$high
  batch_ids <- split(seq_along(files), ceiling(seq_along(files) / batch_size))
  conversion_log <- vector("list", length(files))
  total_records <- 0L
  total_low <- 0L
  total_high <- 0L

  for (batch_index in seq_along(batch_ids)) {
    indices <- batch_ids[[batch_index]]
    process_one <- function(file_index) {
      path <- files[[file_index]]
      result <- tryCatch(
        read_aireadi_json(path, low_mapping, high_mapping),
        error = function(error) error
      )
      if (inherits(result, "error")) {
        return(list(
          data = NULL,
          log = data.frame(
            source_file = path,
            status = "failed",
            records = NA_integer_,
            message = conditionMessage(result),
            stringsAsFactors = FALSE
          ),
          low = 0L,
          high = 0L
        ))
      }
      list(
        data = result,
        log = data.frame(
          source_file = path,
          status = "success",
          records = nrow(result),
          message = "",
          stringsAsFactors = FALSE
        )
        ,
        low = sum(result$glucose_censor == "low"),
        high = sum(result$glucose_censor == "high")
      )
    }

    results <- if (workers > 1L && .Platform$OS.type != "windows") {
      parallel::mclapply(
        indices,
        process_one,
        mc.cores = min(workers, length(indices)),
        mc.preschedule = FALSE
      )
    } else {
      lapply(indices, process_one)
    }
    for (j in seq_along(indices)) {
      conversion_log[[indices[[j]]]] <- results[[j]]$log
    }
    batch_data <- dplyr::bind_rows(lapply(results, `[[`, "data"))
    total_records <- total_records + nrow(batch_data)
    total_low <- total_low + sum(vapply(
      results,
      `[[`,
      numeric(1),
      "low"
    ))
    total_high <- total_high + sum(vapply(
      results,
      `[[`,
      numeric(1),
      "high"
    ))
    if (nrow(batch_data)) {
      arrow::write_parquet(
        batch_data,
        file.path(output_path, sprintf("part-%05d.parquet", batch_index)),
        compression = config$outputs$compression %||% "zstd"
      )
    }
    cat(
      sprintf(
        "Converted batch %d/%d (%d/%d source files)\n",
        batch_index,
        length(batch_ids),
        max(indices),
        length(files)
      )
    )
  }

  log_data <- dplyr::bind_rows(conversion_log)
  utils::write.csv(
    log_data,
    file.path(output_path, "conversion_log.csv"),
    row.names = FALSE
  )
  failed <- sum(log_data$status == "failed")
  manifest <- list(
    created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    source_release = config$datasets$aireadi$release,
    source_root = json_root,
    source_manifest = config$datasets$aireadi$manifest_path,
    output_path = output_path,
    source_file_count = length(files),
    converted_file_count = sum(log_data$status == "success"),
    failed_file_count = failed,
    record_count = total_records,
    low_censored_record_count = total_low,
    high_censored_record_count = total_high,
    low_numeric_mapping = low_mapping,
    high_numeric_mapping = high_mapping,
    original_censor_code_preserved = TRUE,
    output_format = "Parquet",
    compression = config$outputs$compression %||% "zstd",
    conversion_workers = workers,
    batch_size = batch_size
  )
  yaml::write_yaml(manifest, file.path(output_path, "conversion_manifest.yaml"))
  if (failed > 0L) {
    warning(failed, " AI-READI files failed conversion; see conversion_log.csv.")
  }
  output_path
}

sample_reference_for_benchmark <- function(config) {
  parquet_path <- resolve_config_path(
    config$datasets$benchmark_reference$parquet_path,
    config$.config_path,
    must_work = TRUE
  )
  dataset <- arrow::open_dataset(
    parquet_sources(parquet_path),
    format = "parquet"
  ) |>
    dplyr::transmute(
      patient_id = as.character(patient_id),
      timestamp = timestamp,
      glucose_mg_dl = as.numeric(glucose_mg_dl)
    )

  patient_counts <- dataset |>
    dplyr::group_by(patient_id) |>
    dplyr::summarise(n_records = dplyr::n(), .groups = "drop") |>
    dplyr::collect() |>
    dplyr::filter(
      n_records >= config$benchmark$eligible_min_records_per_patient
    ) |>
    dplyr::arrange(patient_id)

  if (!nrow(patient_counts)) {
    stop(
      "No reference participants meet the benchmark record-count requirement.",
      call. = FALSE
    )
  }
  set.seed(config$project$random_seed)
  selected_ids <- sample(
    patient_counts$patient_id,
    min(config$benchmark$sample_patients, nrow(patient_counts)),
    replace = FALSE
  )

  dataset |>
    dplyr::filter(patient_id %in% selected_ids) |>
    dplyr::collect() |>
    dplyr::filter(
      !is.na(patient_id),
      !is.na(timestamp),
      !is.na(glucose_mg_dl)
    ) |>
    dplyr::arrange(patient_id, timestamp)
}

add_benchmark_truth_columns <- function(data) {
  truth_columns <- paste0(
    "truth_",
    c(
      "exact_duplicate",
      "conflicting_same_timestamp",
      "near_boundary_timestamp",
      "out_of_bound_glucose"
    )
  )
  data$.benchmark_row_id <- seq_len(nrow(data))
  for (column in truth_columns) {
    data[[column]] <- FALSE
  }
  data
}

choose_benchmark_rows <- function(
    data,
    candidates,
    requested,
    seed,
    unavailable = integer()) {
  candidates <- setdiff(candidates, unavailable)
  if (!length(candidates)) {
    return(integer())
  }
  set.seed(seed)
  sample(candidates, min(requested, length(candidates)), replace = FALSE)
}

inject_benchmark_errors <- function(data, config) {
  requested <- config$benchmark$injections_per_type
  seed <- config$project$random_seed
  corrupted <- add_benchmark_truth_columns(data)
  baseline_detection <- detect_benchmark_errors(corrupted, config)
  baseline_clean_rows <- baseline_detection$.benchmark_row_id[
    !baseline_detection$detected_exact_duplicate &
      !baseline_detection$detected_conflicting_same_timestamp &
      !baseline_detection$detected_near_boundary_timestamp &
      !baseline_detection$detected_out_of_bound_glucose
  ]
  next_id <- nrow(corrupted) + 1L
  unavailable <- integer()

  exact_rows <- choose_benchmark_rows(
    corrupted,
    baseline_clean_rows,
    requested,
    seed + 1L,
    unavailable
  )
  unavailable <- union(unavailable, exact_rows)
  if (length(exact_rows)) {
    corrupted$truth_exact_duplicate[exact_rows] <- TRUE
    copies <- corrupted[exact_rows, , drop = FALSE]
    copies$.benchmark_row_id <- seq.int(next_id, length.out = nrow(copies))
    next_id <- next_id + nrow(copies)
    copies$truth_exact_duplicate <- TRUE
    corrupted <- dplyr::bind_rows(corrupted, copies)
  }

  conflict_rows <- choose_benchmark_rows(
    corrupted,
    baseline_clean_rows,
    requested,
    seed + 2L,
    unavailable
  )
  unavailable <- union(unavailable, conflict_rows)
  if (length(conflict_rows)) {
    corrupted$truth_conflicting_same_timestamp[conflict_rows] <- TRUE
    copies <- corrupted[conflict_rows, , drop = FALSE]
    copies$.benchmark_row_id <- seq.int(next_id, length.out = nrow(copies))
    next_id <- next_id + nrow(copies)
    copies$truth_conflicting_same_timestamp <- TRUE
    copies$glucose_mg_dl <- pmin(
      config$analysis$glucose$valid_max,
      pmax(
        config$analysis$glucose$valid_min,
        copies$glucose_mg_dl +
          ifelse(copies$glucose_mg_dl <= 371, 30, -30)
      )
    )
    corrupted <- dplyr::bind_rows(corrupted, copies)
  }

  ordered_original <- corrupted[seq_len(nrow(data)), , drop = FALSE] |>
    dplyr::arrange(patient_id, timestamp) |>
    dplyr::group_by(patient_id) |>
    dplyr::mutate(
      prior_timestamp = dplyr::lag(timestamp),
      gap_seconds = as.numeric(difftime(
        timestamp,
        prior_timestamp,
        units = "secs"
      ))
    ) |>
    dplyr::ungroup()
  boundary_candidates <- ordered_original$.benchmark_row_id[
    !is.na(ordered_original$gap_seconds) &
      ordered_original$gap_seconds == 300 &
      ordered_original$.benchmark_row_id %in% baseline_clean_rows
  ]
  boundary_rows <- choose_benchmark_rows(
    corrupted,
    boundary_candidates,
    requested,
    seed + 3L,
    unavailable
  )
  unavailable <- union(unavailable, boundary_rows)
  if (length(boundary_rows)) {
    shifts <- rep(
      config$benchmark$near_boundary_shift_seconds,
      length.out = length(boundary_rows)
    )
    row_positions <- match(boundary_rows, corrupted$.benchmark_row_id)
    corrupted$timestamp[row_positions] <-
      corrupted$timestamp[row_positions] - shifts
    corrupted$truth_near_boundary_timestamp[row_positions] <- TRUE
  }

  extreme_rows <- choose_benchmark_rows(
    corrupted,
    baseline_clean_rows,
    requested,
    seed + 4L,
    unavailable
  )
  if (length(extreme_rows)) {
    values <- rep(
      config$benchmark$out_of_bound_values,
      length.out = length(extreme_rows)
    )
    row_positions <- match(extreme_rows, corrupted$.benchmark_row_id)
    corrupted$glucose_mg_dl[row_positions] <- values
    corrupted$truth_out_of_bound_glucose[row_positions] <- TRUE
  }

  corrupted |>
    dplyr::arrange(patient_id, timestamp, .benchmark_row_id)
}

detect_benchmark_errors <- function(data, config) {
  detected <- data |>
    dplyr::group_by(patient_id, timestamp, glucose_mg_dl) |>
    dplyr::mutate(
      detected_exact_duplicate = dplyr::n() > 1L
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(patient_id, timestamp) |>
    dplyr::mutate(
      detected_conflicting_same_timestamp =
        dplyr::n_distinct(glucose_mg_dl) > 1L
    ) |>
    dplyr::ungroup() |>
    dplyr::arrange(patient_id, timestamp, .benchmark_row_id) |>
    dplyr::group_by(patient_id) |>
    dplyr::mutate(
      prior_timestamp = dplyr::lag(timestamp),
      detected_gap_seconds = as.numeric(difftime(
        timestamp,
        prior_timestamp,
        units = "secs"
      )),
      detected_near_boundary_timestamp =
        !is.na(detected_gap_seconds) &
        detected_gap_seconds >= 297 &
        detected_gap_seconds <= 299
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      detected_out_of_bound_glucose =
        glucose_mg_dl < config$analysis$glucose$valid_min |
        glucose_mg_dl > config$analysis$glucose$valid_max
    )
  detected
}

score_benchmark_detection <- function(detected, baseline_detected) {
  error_types <- c(
    "exact_duplicate",
    "conflicting_same_timestamp",
    "near_boundary_timestamp",
    "out_of_bound_glucose"
  )
  dplyr::bind_rows(lapply(error_types, function(error_type) {
    truth <- detected[[paste0("truth_", error_type)]]
    prediction <- detected[[paste0("detected_", error_type)]]
    baseline_column <- paste0("detected_", error_type)
    baseline_match <- match(
      detected$.benchmark_row_id,
      baseline_detected$.benchmark_row_id
    )
    baseline_prediction <- baseline_detected[[baseline_column]][baseline_match]
    baseline_prediction[is.na(baseline_prediction)] <- FALSE
    incremental_prediction <- prediction & !baseline_prediction
    recovered_truth <- sum(truth & prediction, na.rm = TRUE)
    incremental_nontruth <- sum(
      !truth & incremental_prediction,
      na.rm = TRUE
    )
    incremental_true <- sum(
      truth & incremental_prediction,
      na.rm = TRUE
    )
    data.frame(
      error_type = error_type,
      injected_positive_rows = sum(truth, na.rm = TRUE),
      baseline_flagged_rows = sum(
        baseline_detected[[baseline_column]],
        na.rm = TRUE
      ),
      corrupted_flagged_rows = sum(prediction, na.rm = TRUE),
      incremental_flagged_rows = sum(
        incremental_prediction,
        na.rm = TRUE
      ),
      recovered_injected_rows = recovered_truth,
      incremental_nontruth_rows = incremental_nontruth,
      incremental_precision = ifelse(
        incremental_true + incremental_nontruth > 0,
        incremental_true /
          (incremental_true + incremental_nontruth),
        NA_real_
      ),
      recovery_recall = ifelse(
        sum(truth, na.rm = TRUE) > 0,
        recovered_truth / sum(truth, na.rm = TRUE),
        NA_real_
      ),
      stringsAsFactors = FALSE
    )
  }))
}

clean_benchmark_data <- function(detected, config) {
  cleaned <- detected |>
    dplyr::filter(!detected_out_of_bound_glucose) |>
    dplyr::group_by(patient_id, timestamp, glucose_mg_dl) |>
    dplyr::slice_min(.benchmark_row_id, n = 1L, with_ties = FALSE) |>
    dplyr::ungroup()

  conflict_keys <- cleaned |>
    dplyr::group_by(patient_id, timestamp) |>
    dplyr::summarise(
      conflicting = dplyr::n_distinct(glucose_mg_dl) > 1L,
      .groups = "drop"
    ) |>
    dplyr::filter(conflicting) |>
    dplyr::select(patient_id, timestamp)
  if (nrow(conflict_keys)) {
    cleaned <- dplyr::anti_join(
      cleaned,
      conflict_keys,
      by = c("patient_id", "timestamp")
    )
  }

  cleaned <- cleaned |>
    dplyr::arrange(patient_id, timestamp, .benchmark_row_id) |>
    dplyr::group_by(patient_id) |>
    dplyr::mutate(
      prior_timestamp = dplyr::lag(timestamp),
      gap_seconds = as.numeric(difftime(
        timestamp,
        prior_timestamp,
        units = "secs"
      )),
      timestamp = dplyr::if_else(
        !is.na(gap_seconds) & gap_seconds >= 297 & gap_seconds <= 299,
        prior_timestamp + as.difftime(
          config$analysis$window$interval_minutes,
          units = "mins"
        ),
        timestamp
      )
    ) |>
    dplyr::ungroup()

  cleaned |>
    dplyr::select(
      patient_id,
      timestamp,
      glucose_mg_dl
    ) |>
    dplyr::arrange(patient_id, timestamp)
}

summarise_metric_restoration <- function(
    reference_metrics,
    corrupted_metrics,
    restored_metrics) {
  metric_names <- metric_column_names()
  metric_names <- metric_names[
    metric_names %in% names(reference_metrics) &
      metric_names %in% names(corrupted_metrics) &
      metric_names %in% names(restored_metrics)
  ]
  joined <- reference_metrics |>
    dplyr::inner_join(
      corrupted_metrics,
      by = "patient_id",
      suffix = c("_reference", "_corrupted")
    ) |>
    dplyr::inner_join(
      restored_metrics,
      by = "patient_id"
    )

  dplyr::bind_rows(lapply(metric_names, function(metric) {
    reference <- joined[[paste0(metric, "_reference")]]
    corrupted <- joined[[paste0(metric, "_corrupted")]]
    restored <- joined[[metric]]
    corrupted_error <- abs(corrupted - reference)
    restored_error <- abs(restored - reference)
    data.frame(
      metric = metric,
      n_patients = sum(stats::complete.cases(
        reference,
        corrupted,
        restored
      )),
      corrupted_mean_absolute_error = mean(
        corrupted_error,
        na.rm = TRUE
      ),
      restored_mean_absolute_error = mean(
        restored_error,
        na.rm = TRUE
      ),
      relative_error_reduction_pct = ifelse(
        mean(corrupted_error, na.rm = TRUE) > 0,
        100 * (
          1 -
          mean(restored_error, na.rm = TRUE) /
            mean(corrupted_error, na.rm = TRUE)
        ),
        NA_real_
      ),
      stringsAsFactors = FALSE
    )
  }))
}

summarise_baseline_modification <- function(
    reference_metrics,
    baseline_cleaned_metrics) {
  changes <- make_metric_changes(
    reference_metrics,
    baseline_cleaned_metrics
  )$long
  changes |>
    dplyr::group_by(metric) |>
    dplyr::summarise(
      n_patients = sum(stats::complete.cases(raw, cleaned)),
      patients_changed = sum(
        !is.na(absolute_delta) & absolute_delta > 0
      ),
      mean_absolute_change = mean(absolute_delta, na.rm = TRUE),
      median_absolute_change = stats::median(
        absolute_delta,
        na.rm = TRUE
      ),
      maximum_absolute_change = max(absolute_delta, na.rm = TRUE),
      .groups = "drop"
    )
}

run_injection_benchmark_analysis <- function(config_path) {
  config <- read_analysis_config(config_path)
  reference <- sample_reference_for_benchmark(config)
  baseline_prepared <- add_benchmark_truth_columns(reference)
  baseline_detected <- detect_benchmark_errors(
    baseline_prepared,
    config
  )
  baseline_cleaned <- clean_benchmark_data(
    baseline_detected,
    config
  )
  corrupted <- inject_benchmark_errors(reference, config)
  detected <- detect_benchmark_errors(corrupted, config)
  detection_performance <- score_benchmark_detection(
    detected,
    baseline_detected
  )
  restored <- clean_benchmark_data(detected, config)

  reference_metrics <- compute_patient_metrics_data_frame(
    reference,
    config,
    include_episodes = FALSE
  )
  baseline_cleaned_metrics <- compute_patient_metrics_data_frame(
    baseline_cleaned,
    config,
    include_episodes = FALSE
  )
  corrupted_metrics <- compute_patient_metrics_data_frame(
    corrupted,
    config,
    include_episodes = FALSE
  )
  restored_metrics <- compute_patient_metrics_data_frame(
    restored,
    config,
    include_episodes = FALSE
  )
  restoration_summary <- summarise_metric_restoration(
    baseline_cleaned_metrics,
    corrupted_metrics,
    restored_metrics
  )
  baseline_modification <- summarise_baseline_modification(
    reference_metrics,
    baseline_cleaned_metrics
  )

  base_directory <- resolve_config_path(
    config$outputs$injection_benchmark_dir,
    config$.config_path,
    must_work = FALSE
  )
  run <- timestamped_run_directory(base_directory, "injection-benchmark")
  compression <- config$outputs$compression %||% "zstd"
  arrow::write_parquet(
    reference_metrics,
    file.path(run$output_directory, "patient_metrics_reference.parquet"),
    compression = compression
  )
  arrow::write_parquet(
    baseline_cleaned_metrics,
    file.path(
      run$output_directory,
      "patient_metrics_baseline_cleaned.parquet"
    ),
    compression = compression
  )
  arrow::write_parquet(
    corrupted_metrics,
    file.path(run$output_directory, "patient_metrics_corrupted.parquet"),
    compression = compression
  )
  arrow::write_parquet(
    restored_metrics,
    file.path(run$output_directory, "patient_metrics_restored.parquet"),
    compression = compression
  )
  utils::write.csv(
    detection_performance,
    file.path(run$output_directory, "detection_performance.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    baseline_modification,
    file.path(run$output_directory, "baseline_modification.csv"),
    row.names = FALSE
  )
  utils::write.csv(
    restoration_summary,
    file.path(run$output_directory, "metric_restoration.csv"),
    row.names = FALSE
  )

  manifest <- list(
    run_id = run$run_id,
    created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    project_version = config$project$version,
    config_path = config$.config_path,
    config_md5 = unname(tools::md5sum(config$.config_path)),
    data_contract_path = resolve_config_path(
      config$project$data_contract_path,
      config$.config_path,
      must_work = TRUE
    ),
    data_contract_md5 = unname(tools::md5sum(resolve_config_path(
      config$project$data_contract_path,
      config$.config_path,
      must_work = TRUE
    ))),
    workflow_path = file.path(
      config$.analysis_root,
      "R",
      "cgm_workflow.R"
    ),
    workflow_md5 = unname(tools::md5sum(file.path(
      config$.analysis_root,
      "R",
      "cgm_workflow.R"
    ))),
    reference_parquet_path = config$datasets$benchmark_reference$parquet_path,
    selected_patient_count = dplyr::n_distinct(reference$patient_id),
    reference_record_count = nrow(reference),
    baseline_cleaned_record_count = nrow(baseline_cleaned),
    corrupted_record_count = nrow(corrupted),
    restored_record_count = nrow(restored),
    injections_per_type_requested =
      config$benchmark$injections_per_type,
    random_seed = config$project$random_seed,
    outputs = sort(list.files(run$output_directory)),
    r_version = R.version.string,
    package_versions = list(
      arrow = as.character(utils::packageVersion("arrow")),
      dplyr = as.character(utils::packageVersion("dplyr")),
      yaml = as.character(utils::packageVersion("yaml"))
    )
  )
  yaml::write_yaml(
    manifest,
    file.path(run$output_directory, "run_manifest.yaml")
  )
  run$output_directory
}

# Read Parquet files into one data frame, keeping rows in input-file order and
# in row order within each file. Arrow dataset scans do not guarantee order
# across files, so row-position identifiers (source_record_index) and
# order-dependent rules (TIME-003, DUP-001 keep-first) would otherwise vary
# from run to run. Types follow the dataset schema, as a dataset scan would;
# a column absent from one file is filled with nulls.
collect_parquet_in_file_order <- function(input_files, columns) {
  dataset_schema <- arrow::open_dataset(input_files, format = "parquet")$schema
  columns <- intersect(columns, names(dataset_schema))
  target <- arrow::schema(lapply(columns, function(name) {
    dataset_schema$GetFieldByName(name)
  }))
  tables <- lapply(input_files, function(path) {
    table <- arrow::read_parquet(path, as_data_frame = FALSE)
    for (name in setdiff(columns, names(table))) {
      table[[name]] <- arrow::Array$create(rep(NA, table$num_rows))$cast(
        target$GetFieldByName(name)$type
      )
    }
    table$SelectColumns(match(columns, names(table)) - 1L)$cast(target)
  })
  as.data.frame(do.call(arrow::concat_tables, tables))
}
