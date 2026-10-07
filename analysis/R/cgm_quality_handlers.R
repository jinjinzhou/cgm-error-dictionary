# Deterministic, audit-only handlers for priority CGM quality rules.
#
# These functions detect and report candidate conflicts. They do not modify
# timestamps, select a glucose value, or apply an exclusion.

required_binning_fields <- function() {
  c(
    "interval_minutes",
    "origin_utc",
    "closure",
    "timezone",
    "rounding"
  )
}

parse_binning_origin <- function(value) {
  if (inherits(value, "POSIXt")) {
    parsed <- as.POSIXct(value, tz = "UTC")
  } else {
    parsed <- as.POSIXct(
      as.character(value),
      format = "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    )
  }
  if (length(parsed) != 1L || is.na(parsed)) {
    stop(
      "Binning contract origin_utc must be one UTC ISO-8601 instant ending in Z.",
      call. = FALSE
    )
  }
  parsed
}

normalize_binning_contract <- function(contract) {
  if (!is.list(contract)) {
    stop("Binning contract must be a named list.", call. = FALSE)
  }
  missing_fields <- setdiff(required_binning_fields(), names(contract))
  if (length(missing_fields)) {
    stop(
      "Binning contract is missing: ",
      paste(missing_fields, collapse = ", "),
      call. = FALSE
    )
  }

  interval_minutes <- suppressWarnings(as.numeric(contract$interval_minutes))
  if (length(interval_minutes) != 1L || !is.finite(interval_minutes) ||
      interval_minutes <= 0) {
    stop("Binning interval_minutes must be one positive number.", call. = FALSE)
  }

  normalized <- list(
    interval_minutes = interval_minutes,
    origin_utc = format(
      parse_binning_origin(contract$origin_utc),
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    closure = as.character(contract$closure),
    timezone = as.character(contract$timezone),
    rounding = as.character(contract$rounding)
  )
  scalar_character_fields <- c("closure", "timezone", "rounding")
  invalid_scalar <- vapply(
    normalized[scalar_character_fields],
    function(value) length(value) != 1L || is.na(value) || !nzchar(value),
    logical(1)
  )
  if (any(invalid_scalar)) {
    stop(
      "Binning contract fields must be single nonblank values: ",
      paste(scalar_character_fields[invalid_scalar], collapse = ", "),
      call. = FALSE
    )
  }
  normalized
}

binning_contract_mismatches <- function(stage_contracts) {
  if (!is.list(stage_contracts) || length(stage_contracts) < 2L) {
    stop("Provide binning contracts for at least two named stages.", call. = FALSE)
  }
  if (is.null(names(stage_contracts)) || any(!nzchar(names(stage_contracts))) ||
      anyDuplicated(names(stage_contracts))) {
    stop("Every binning stage must have a unique nonblank name.", call. = FALSE)
  }
  normalized <- lapply(stage_contracts, normalize_binning_contract)
  reference_stage <- names(normalized)[[1]]
  reference <- normalized[[1]]
  rows <- list()
  row_index <- 0L
  for (stage in names(normalized)[-1]) {
    for (field in required_binning_fields()) {
      expected <- as.character(reference[[field]])
      observed <- as.character(normalized[[stage]][[field]])
      if (!identical(expected, observed)) {
        row_index <- row_index + 1L
        rows[[row_index]] <- data.frame(
          stage = stage,
          field = field,
          reference_stage = reference_stage,
          expected = expected,
          observed = observed,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  if (!length(rows)) {
    return(data.frame(
      stage = character(),
      field = character(),
      reference_stage = character(),
      expected = character(),
      observed = character(),
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}

validate_binning_contract <- function(contract) {
  normalized <- normalize_binning_contract(contract)
  supported <- list(
    closure = "left_closed_right_open",
    timezone = "UTC",
    rounding = "floor"
  )
  unsupported <- names(supported)[vapply(
    names(supported),
    function(field) !identical(normalized[[field]], supported[[field]]),
    logical(1)
  )]
  if (length(unsupported)) {
    details <- vapply(
      unsupported,
      function(field) paste0(field, "=", normalized[[field]]),
      character(1)
    )
    stop(
      "The reference implementation does not support: ",
      paste(details, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(normalized)
}

assert_consistent_binning_contracts <- function(stage_contracts) {
  mismatches <- binning_contract_mismatches(stage_contracts)
  if (nrow(mismatches)) {
    details <- paste0(
      mismatches$stage,
      ".",
      mismatches$field,
      "=",
      mismatches$observed,
      " (expected ",
      mismatches$expected,
      ")"
    )
    stop(
      "Inconsistent binning contracts: ",
      paste(details, collapse = "; "),
      call. = FALSE
    )
  }
  validate_binning_contract(stage_contracts[[1]])
  invisible(TRUE)
}

canonical_bin_start <- function(timestamp, contract) {
  normalized <- validate_binning_contract(contract)
  if (inherits(timestamp, "POSIXt")) {
    parsed <- as.POSIXct(timestamp, tz = "UTC")
  } else {
    parsed <- as.POSIXct(as.character(timestamp), tz = "UTC")
  }
  origin <- parse_binning_origin(normalized$origin_utc)
  width_seconds <- normalized$interval_minutes * 60
  seconds_from_origin <- as.numeric(parsed) - as.numeric(origin)
  binned_seconds <- as.numeric(origin) +
    floor(seconds_from_origin / width_seconds) * width_seconds
  result <- as.POSIXct(binned_seconds, origin = "1970-01-01", tz = "UTC")
  result[is.na(parsed)] <- as.POSIXct(NA, tz = "UTC")
  result
}

assert_quality_columns <- function(data, mappings) {
  if (!is.data.frame(data)) {
    stop("Quality-rule input must be a data frame.", call. = FALSE)
  }
  requested <- unname(unlist(mappings, use.names = FALSE))
  missing_columns <- setdiff(requested, names(data))
  if (length(missing_columns)) {
    stop(
      "Quality-rule input is missing columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

empty_dual_clock_conflicts <- function() {
  data.frame(
    rule_id = character(),
    patient_id = character(),
    anchor_clock = character(),
    anchor_bin_start = as.POSIXct(character(), tz = "UTC"),
    distinct_mapped_bins = integer(),
    affected_record_count = integer(),
    mapped_time_span_seconds = numeric(),
    stringsAsFactors = FALSE
  )
}

summarize_clock_conflicts <- function(data, rule_id, anchor_clock) {
  if (!nrow(data)) return(empty_dual_clock_conflicts())
  anchor_column <- if (anchor_clock == "display") ".display_bin" else ".system_bin"
  mapped_column <- if (anchor_clock == "display") ".system_bin" else ".display_bin"
  grouped <- data |>
    dplyr::group_by(.data$.patient_id, .data[[anchor_column]]) |>
    dplyr::summarise(
      distinct_mapped_bins = dplyr::n_distinct(.data[[mapped_column]]),
      affected_record_count = dplyr::n(),
      mapped_time_span_seconds = as.numeric(
        difftime(
          max(.data[[mapped_column]]),
          min(.data[[mapped_column]]),
          units = "secs"
        )
      ),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$distinct_mapped_bins > 1L)
  if (!nrow(grouped)) return(empty_dual_clock_conflicts())
  names(grouped)[[2]] <- "anchor_bin_start"
  grouped |>
    dplyr::mutate(
      rule_id = rule_id,
      anchor_clock = anchor_clock,
      .before = 1L
    ) |>
    dplyr::rename(patient_id = ".patient_id") |>
    dplyr::select(dplyr::all_of(c(
      "rule_id",
      "patient_id",
      "anchor_clock",
      "anchor_bin_start",
      "distinct_mapped_bins",
      "affected_record_count",
      "mapped_time_span_seconds"
    ))) |>
    as.data.frame(stringsAsFactors = FALSE)
}

detect_dual_clock_bin_conflicts <- function(
    data,
    patient_col,
    display_col,
    system_col,
    contract) {
  assert_quality_columns(data, c(patient_col, display_col, system_col))
  validate_binning_contract(contract)
  working <- data.frame(
    .patient_id = as.character(data[[patient_col]]),
    .display_bin = canonical_bin_start(data[[display_col]], contract),
    .system_bin = canonical_bin_start(data[[system_col]], contract),
    stringsAsFactors = FALSE
  )
  working <- working[
    !is.na(working$.patient_id) & nzchar(working$.patient_id) &
      !is.na(working$.display_bin) & !is.na(working$.system_bin),
    ,
    drop = FALSE
  ]
  dplyr::bind_rows(
    summarize_clock_conflicts(working, "DUP-002", "display"),
    summarize_clock_conflicts(working, "DUP-003", "system")
  ) |>
    dplyr::arrange(.data$rule_id, .data$patient_id, .data$anchor_bin_start) |>
    as.data.frame(stringsAsFactors = FALSE)
}

empty_unresolved_bins <- function() {
  data.frame(
    rule_id = character(),
    patient_id = character(),
    standardized_bin_start = as.POSIXct(character(), tz = "UTC"),
    affected_record_count = integer(),
    within_bin_glucose_range = numeric(),
    stringsAsFactors = FALSE
  )
}

detect_unresolved_bin_observations <- function(
    data,
    patient_col,
    standardized_timestamp_col,
    contract,
    glucose_col = NULL) {
  mappings <- c(patient_col, standardized_timestamp_col)
  if (!is.null(glucose_col)) mappings <- c(mappings, glucose_col)
  assert_quality_columns(data, mappings)
  validate_binning_contract(contract)
  glucose <- if (is.null(glucose_col)) {
    rep(NA_real_, nrow(data))
  } else {
    suppressWarnings(as.numeric(data[[glucose_col]]))
  }
  working <- data.frame(
    .patient_id = as.character(data[[patient_col]]),
    .standardized_bin_start = canonical_bin_start(
      data[[standardized_timestamp_col]],
      contract
    ),
    .glucose = glucose,
    stringsAsFactors = FALSE
  )
  working <- working[
    !is.na(working$.patient_id) & nzchar(working$.patient_id) &
      !is.na(working$.standardized_bin_start),
    ,
    drop = FALSE
  ]
  if (!nrow(working)) return(empty_unresolved_bins())
  result <- working |>
    dplyr::group_by(.data$.patient_id, .data$.standardized_bin_start) |>
    dplyr::summarise(
      affected_record_count = dplyr::n(),
      within_bin_glucose_range = if (all(is.na(.data$.glucose))) {
        NA_real_
      } else {
        diff(range(.data$.glucose, na.rm = TRUE))
      },
      .groups = "drop"
    ) |>
    dplyr::filter(.data$affected_record_count > 1L)
  if (!nrow(result)) return(empty_unresolved_bins())
  result |>
    dplyr::mutate(rule_id = "BIN-001", .before = 1L) |>
    dplyr::rename(
      patient_id = ".patient_id",
      standardized_bin_start = ".standardized_bin_start"
    ) |>
    dplyr::arrange(.data$patient_id, .data$standardized_bin_start) |>
    as.data.frame(stringsAsFactors = FALSE)
}

empty_fixed_shift_sequences <- function() {
  data.frame(
    rule_id = character(),
    patient_id = character(),
    reference_start = as.POSIXct(character(), tz = "UTC"),
    reference_end = as.POSIXct(character(), tz = "UTC"),
    candidate_start = as.POSIXct(character(), tz = "UTC"),
    candidate_end = as.POSIXct(character(), tz = "UTC"),
    maximal_reference_start = as.POSIXct(character(), tz = "UTC"),
    maximal_reference_end = as.POSIXct(character(), tz = "UTC"),
    maximal_candidate_start = as.POSIXct(character(), tz = "UTC"),
    maximal_candidate_end = as.POSIXct(character(), tz = "UTC"),
    estimated_shift_minutes = numeric(),
    aligned_pair_count = integer(),
    maximal_aligned_pair_count = integer(),
    value_match_count = integer(),
    agreement = numeric(),
    expected_interval_minutes = numeric(),
    windows_overlap = logical(),
    stringsAsFactors = FALSE
  )
}

# Index of the reading one cadence step after each reading (within the
# tolerance), or NA. Timestamps must be sorted.
dup004_next_regular_reading <- function(timestamp_seconds, step_seconds,
                                        tolerance_seconds) {
  n <- length(timestamp_seconds)
  if (!n) return(integer())
  target <- timestamp_seconds + step_seconds
  first <- findInterval(target - tolerance_seconds, timestamp_seconds,
                        left.open = TRUE) + 1L
  found <- first <= n
  found[found] <- timestamp_seconds[first[found]] <= target[found] + tolerance_seconds
  first[!found] <- NA_integer_
  as.integer(first)
}

# Shifts (in seconds) at which a window of minimum_sequence_length regularly
# spaced readings recurs with identical values. Windows that contain a
# censored code or fewer than minimum_distinct_values distinct values are
# not used as seeds:
# flat stretches and Low/High runs recur by nature (SIGNAL-002, VALUE-003).
# A pattern that recurs more than maximum_window_repeats times is periodic
# rather than a repeated upload and is not used either. Listed shifts are
# still checked for every window.
dup004_discover_shift_seconds <- function(timestamp_seconds, glucose,
                                          next_reading,
                                          minimum_sequence_length,
                                          minimum_shift_seconds,
                                          censored_values,
                                          maximum_window_repeats,
                                          minimum_distinct_values = 3L) {
  n <- length(timestamp_seconds)
  if (n < 2L * minimum_sequence_length) return(numeric())
  positions <- matrix(NA_integer_, nrow = n, ncol = minimum_sequence_length)
  positions[, 1L] <- seq_len(n)
  for (k in seq_len(minimum_sequence_length - 1L)) {
    previous <- positions[, k]
    positions[, k + 1L] <- ifelse(is.na(previous), NA_integer_,
                                  next_reading[pmax(previous, 1L)])
  }
  complete <- stats::complete.cases(positions)
  if (sum(complete) < 2L) return(numeric())
  positions <- positions[complete, , drop = FALSE]
  values <- matrix(glucose[positions], nrow = nrow(positions))
  usable <- rowSums(matrix(values %in% censored_values, nrow = nrow(values))) == 0L &
    apply(values, 1L, function(v) length(unique(v)) >= minimum_distinct_values)
  if (sum(usable) < 2L) return(numeric())
  starts <- positions[usable, 1L]
  keys <- apply(values[usable, , drop = FALSE], 1L, paste, collapse = ",")
  groups <- split(starts, keys)
  groups <- groups[lengths(groups) >= 2L & lengths(groups) <= maximum_window_repeats]
  if (!length(groups)) return(numeric())
  shifts <- unlist(lapply(groups, function(start) {
    pairs <- utils::combn(sort(start), 2L)
    timestamp_seconds[pairs[2L, ]] - timestamp_seconds[pairs[1L, ]]
  }), use.names = FALSE)
  sort(unique(shifts[shifts > minimum_shift_seconds]))
}

detect_fixed_shift_sequences <- function(
    data,
    patient_col,
    timestamp_col,
    glucose_col,
    minimum_sequence_length = 12L,
    minimum_value_agreement = 0.95,
    candidate_shift_minutes = c(60, 300, 1440),
    expected_interval_minutes = 5,
    interval_tolerance_seconds = 1,
    require_non_overlapping_windows = TRUE,
    search_any_shift = TRUE,
    censored_values = c(39, 401),
    maximum_window_repeats = 20L,
    minimum_distinct_values = 3L,
    any_shift_minimum_sequence_length = 36L) {
  assert_quality_columns(data, c(patient_col, timestamp_col, glucose_col))

  minimum_sequence_length <- suppressWarnings(
    as.integer(minimum_sequence_length)
  )
  minimum_value_agreement <- suppressWarnings(
    as.numeric(minimum_value_agreement)
  )
  candidate_shift_minutes <- suppressWarnings(
    as.numeric(candidate_shift_minutes)
  )
  expected_interval_minutes <- suppressWarnings(
    as.numeric(expected_interval_minutes)
  )
  interval_tolerance_seconds <- suppressWarnings(
    as.numeric(interval_tolerance_seconds)
  )
  if (length(minimum_sequence_length) != 1L ||
      is.na(minimum_sequence_length) || minimum_sequence_length < 2L) {
    stop("minimum_sequence_length must be one integer of at least 2.", call. = FALSE)
  }
  if (length(minimum_value_agreement) != 1L ||
      !is.finite(minimum_value_agreement) ||
      minimum_value_agreement <= 0 || minimum_value_agreement > 1) {
    stop("minimum_value_agreement must be in (0, 1].", call. = FALSE)
  }
  if (!length(candidate_shift_minutes) ||
      any(!is.finite(candidate_shift_minutes)) ||
      any(candidate_shift_minutes <= 0)) {
    stop("candidate_shift_minutes must contain positive finite values.", call. = FALSE)
  }
  if (length(expected_interval_minutes) != 1L ||
      !is.finite(expected_interval_minutes) ||
      expected_interval_minutes <= 0) {
    stop("expected_interval_minutes must be one positive finite value.", call. = FALSE)
  }
  if (length(interval_tolerance_seconds) != 1L ||
      !is.finite(interval_tolerance_seconds) ||
      interval_tolerance_seconds < 0) {
    stop("interval_tolerance_seconds must be one nonnegative finite value.", call. = FALSE)
  }
  if (length(require_non_overlapping_windows) != 1L ||
      is.na(require_non_overlapping_windows) ||
      !is.logical(require_non_overlapping_windows)) {
    stop("require_non_overlapping_windows must be TRUE or FALSE.", call. = FALSE)
  }
  candidate_shift_minutes <- sort(unique(candidate_shift_minutes))

  expected_interval_seconds <- expected_interval_minutes * 60
  if (isTRUE(require_non_overlapping_windows)) {
    maximum_reference_span_seconds <-
      (minimum_sequence_length - 1L) *
      (expected_interval_seconds + interval_tolerance_seconds)
    overlapping_shifts <-
      candidate_shift_minutes * 60 <= maximum_reference_span_seconds
    if (any(overlapping_shifts)) {
      stop(
        paste0(
          "candidate_shift_minutes would permit overlapping windows for the ",
          "configured sequence length and cadence: ",
          paste(candidate_shift_minutes[overlapping_shifts], collapse = ", "),
          ". Use a longer shift or set require_non_overlapping_windows = FALSE ",
          "only in a separately governed analysis."
        ),
        call. = FALSE
      )
    }
  }

  if (length(search_any_shift) != 1L || is.na(search_any_shift) ||
      !is.logical(search_any_shift)) {
    stop("search_any_shift must be TRUE or FALSE.", call. = FALSE)
  }
  censored_values <- suppressWarnings(as.numeric(unlist(censored_values)))
  if (any(!is.finite(censored_values))) {
    stop("censored_values must be finite numbers.", call. = FALSE)
  }
  minimum_distinct_values <- suppressWarnings(as.integer(minimum_distinct_values))
  if (length(minimum_distinct_values) != 1L || is.na(minimum_distinct_values) ||
      minimum_distinct_values < 1L) {
    stop("minimum_distinct_values must be one integer of at least 1.", call. = FALSE)
  }
  any_shift_minimum_sequence_length <- suppressWarnings(
    as.integer(any_shift_minimum_sequence_length)
  )
  if (length(any_shift_minimum_sequence_length) != 1L ||
      is.na(any_shift_minimum_sequence_length) ||
      any_shift_minimum_sequence_length < minimum_sequence_length) {
    stop(
      "any_shift_minimum_sequence_length must be an integer of at least minimum_sequence_length.",
      call. = FALSE
    )
  }
  maximum_window_repeats <- suppressWarnings(as.integer(maximum_window_repeats))
  if (length(maximum_window_repeats) != 1L || is.na(maximum_window_repeats) ||
      maximum_window_repeats < 2L) {
    stop("maximum_window_repeats must be one integer of at least 2.", call. = FALSE)
  }

  # The current governed defaults (12 readings and 0.95 agreement) require all
  # 12 values to match. Fail closed for a parameter combination that would
  # permit mismatches until a sliding-window implementation is separately
  # specified and tested.
  required_matches <- ceiling(
    minimum_sequence_length * minimum_value_agreement - 1e-12
  )
  if (required_matches < minimum_sequence_length) {
    stop(
      paste(
        "The reference DUP-004 handler currently supports only parameter",
        "combinations that require exact value agreement across the minimum",
        "sequence length."
      ),
      call. = FALSE
    )
  }

  raw_timestamp <- data[[timestamp_col]]
  timestamp <- if (inherits(raw_timestamp, "POSIXt")) {
    as.POSIXct(raw_timestamp, tz = "UTC")
  } else {
    as.POSIXct(as.character(raw_timestamp), tz = "UTC")
  }
  working <- data.frame(
    .patient_id = as.character(data[[patient_col]]),
    .timestamp = timestamp,
    .glucose = suppressWarnings(as.numeric(data[[glucose_col]])),
    .source_row = seq_len(nrow(data)),
    stringsAsFactors = FALSE
  )
  working <- working[
    !is.na(working$.patient_id) & nzchar(working$.patient_id) &
      !is.na(working$.timestamp) & is.finite(working$.glucose),
    ,
    drop = FALSE
  ]
  if (!nrow(working)) return(empty_fixed_shift_sequences())

  duplicate_time <- duplicated(working[c(".patient_id", ".timestamp")]) |
    duplicated(working[c(".patient_id", ".timestamp")], fromLast = TRUE)
  if (any(duplicate_time)) {
    stop(
      paste(
        "DUP-004 requires one observation per participant timestamp;",
        "resolve or separately flag duplicate timestamps first."
      ),
      call. = FALSE
    )
  }

  by_patient <- split(working, working$.patient_id, drop = TRUE)
  findings <- list()
  finding_index <- 0L
  listed_shift_seconds <- candidate_shift_minutes * 60
  for (patient_data in by_patient) {
    patient_data <- patient_data[
      order(patient_data$.timestamp, patient_data$.source_row),
      ,
      drop = FALSE
    ]
    timestamp_seconds <- as.numeric(patient_data$.timestamp)
    glucose <- patient_data$.glucose
    # The next reading one cadence step later (within the tolerance), whether
    # or not another reading lies between them. A repeated block appended with
    # a shift that is not a multiple of the cadence interleaves with the
    # original readings, so adjacency in time order cannot be required.
    next_reading <- dup004_next_regular_reading(
      timestamp_seconds, expected_interval_seconds, interval_tolerance_seconds
    )
    shift_seconds <- listed_shift_seconds
    if (isTRUE(search_any_shift)) {
      shift_seconds <- c(shift_seconds, dup004_discover_shift_seconds(
        timestamp_seconds, glucose, next_reading,
        minimum_sequence_length = any_shift_minimum_sequence_length,
        minimum_shift_seconds = if (isTRUE(require_non_overlapping_windows)) {
          maximum_reference_span_seconds
        } else 0,
        censored_values = censored_values,
        maximum_window_repeats = maximum_window_repeats,
        minimum_distinct_values = max(minimum_distinct_values, 3L)
      ))
    }
    shift_seconds <- sort(unique(shift_seconds))
    for (shift in shift_seconds) {
      # Listed shifts are plausible a priori (an hour, five hours, a day);
      # any other shift needs a longer matching run (the whole aligned run,
      # overlapping or not), because short identical runs recur by chance
      # when glucose changes slowly. The reported nonoverlapping part still
      # needs minimum_sequence_length readings.
      required_length <- if (shift %in% listed_shift_seconds) {
        minimum_sequence_length
      } else {
        any_shift_minimum_sequence_length
      }
      candidate_position <- match(timestamp_seconds + shift, timestamp_seconds)
      reference_position <- which(!is.na(candidate_position))
      if (!length(reference_position)) next
      candidate_position <- candidate_position[reference_position]
      value_matches <- glucose[reference_position] == glucose[candidate_position]
      reference_position <- reference_position[value_matches]
      candidate_position <- candidate_position[value_matches]
      if (length(reference_position) < required_length) next

      continues <- function(position) {
        previous_next <- next_reading[position[-length(position)]]
        !is.na(previous_next) & previous_next == position[-1L]
      }
      run_id <- cumsum(c(
        TRUE,
        !(continues(reference_position) & continues(candidate_position))
      ))
      for (run in split(seq_along(reference_position), run_id)) {
        if (length(run) < required_length) next
        reference_run <- reference_position[run]
        candidate_run <- candidate_position[run]
        maximal_aligned_pair_count <- length(run)
        maximal_reference_run <- reference_run
        maximal_candidate_run <- candidate_run
        if (isTRUE(require_non_overlapping_windows)) {
          nonoverlap_limit <- which(
            patient_data$.timestamp[reference_run] <
              patient_data$.timestamp[candidate_run[[1]]]
          )
          if (length(nonoverlap_limit) < minimum_sequence_length) next
          reference_run <- reference_run[nonoverlap_limit]
          candidate_run <- candidate_run[nonoverlap_limit]
        }
        # A run made of censored codes (Low/High stored as 39/401) repeats
        # whenever glucose stays beyond the device limit; it is not evidence
        # of a repeated upload. Require enough uncensored matching readings.
        if (sum(!(glucose[maximal_reference_run] %in% censored_values)) <
            required_length) next
        # A flat stretch repeats at every shift inside it (SIGNAL-002), so a
        # matching run must vary.
        if (length(unique(glucose[maximal_reference_run])) < minimum_distinct_values) next
        finding_index <- finding_index + 1L
        findings[[finding_index]] <- data.frame(
          rule_id = "DUP-004",
          patient_id = patient_data$.patient_id[[1]],
          reference_start = patient_data$.timestamp[reference_run[[1]]],
          reference_end = patient_data$.timestamp[reference_run[[length(reference_run)]]],
          candidate_start = patient_data$.timestamp[candidate_run[[1]]],
          candidate_end = patient_data$.timestamp[candidate_run[[length(candidate_run)]]],
          maximal_reference_start = patient_data$.timestamp[
            maximal_reference_run[[1]]
          ],
          maximal_reference_end = patient_data$.timestamp[
            maximal_reference_run[[length(maximal_reference_run)]]
          ],
          maximal_candidate_start = patient_data$.timestamp[
            maximal_candidate_run[[1]]
          ],
          maximal_candidate_end = patient_data$.timestamp[
            maximal_candidate_run[[length(maximal_candidate_run)]]
          ],
          estimated_shift_minutes = shift / 60,
          aligned_pair_count = length(reference_run),
          maximal_aligned_pair_count = maximal_aligned_pair_count,
          value_match_count = length(reference_run),
          agreement = 1,
          expected_interval_minutes = expected_interval_minutes,
          windows_overlap = FALSE,
          stringsAsFactors = FALSE
        )
      }
    }
  }

  if (!length(findings)) return(empty_fixed_shift_sequences())
  result <- do.call(rbind, findings)
  result[
    order(
      result$patient_id,
      result$estimated_shift_minutes,
      result$reference_start
    ),
    ,
    drop = FALSE
  ]
}
