# Deterministic synthetic benchmark helpers for DUP-004.
#
# The benchmark evaluates recurrence of the observable exact-sequence
# signature. It does not label a finding as a true ingestion artifact unless
# the sequence was explicitly injected by this benchmark.

dup004_simulate_trace <- function(
    reading_count,
    seed,
    innovation_sd = 3.5,
    autoregressive_coefficient = 0.94,
    circadian_amplitude = 12) {
  set.seed(seed)
  latent <- numeric(reading_count)
  latent[[1]] <- 115 + stats::rnorm(1, sd = innovation_sd)
  for (index in 2:reading_count) {
    target <- 115 + circadian_amplitude *
      sin(2 * pi * (index - 1L) / 288)
    latent[[index]] <- target + autoregressive_coefficient *
      (latent[[index - 1L]] - target) +
      stats::rnorm(1, sd = innovation_sd)
  }
  as.integer(round(pmin(350, pmax(40, latent))))
}

dup004_generate_family <- function(
    scenario,
    participant_count = 50L,
    days = 7L,
    seed = 20260802L) {
  supported <- c(
    "iid_integer",
    "autocorrelated",
    "stable_low_innovation",
    "piecewise_flat",
    "exact_daily_periodic"
  )
  if (!scenario %in% supported) {
    stop("Unsupported DUP-004 benchmark scenario: ", scenario, call. = FALSE)
  }
  participant_count <- as.integer(participant_count)
  days <- as.integer(days)
  if (is.na(participant_count) || participant_count < 1L ||
      is.na(days) || days < 2L) {
    stop("participant_count must be positive and days must be at least 2.", call. = FALSE)
  }

  readings_per_day <- 288L
  reading_count <- days * readings_per_day
  timestamp_origin <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  rows <- vector("list", participant_count)
  scenario_code <- toupper(gsub("[^A-Za-z0-9]", "", scenario))
  for (participant_index in seq_len(participant_count)) {
    participant_seed <- as.integer(seed + participant_index * 7919L)
    glucose <- switch(
      scenario,
      iid_integer = {
        set.seed(participant_seed)
        sample(40:350, reading_count, replace = TRUE)
      },
      autocorrelated = dup004_simulate_trace(
        reading_count,
        participant_seed,
        innovation_sd = 4,
        autoregressive_coefficient = 0.94,
        circadian_amplitude = 14
      ),
      stable_low_innovation = dup004_simulate_trace(
        reading_count,
        participant_seed,
        innovation_sd = 0.55,
        autoregressive_coefficient = 0.995,
        circadian_amplitude = 2
      ),
      piecewise_flat = {
        values <- dup004_simulate_trace(
          reading_count,
          participant_seed,
          innovation_sd = 3,
          autoregressive_coefficient = 0.95,
          circadian_amplitude = 10
        )
        plateau_start <- 120L +
          ((participant_index * 37L) %% (reading_count - 24L - 120L))
        plateau <- plateau_start + 0:23
        values[plateau] <- values[[plateau_start]]
        values
      },
      exact_daily_periodic = {
        day_template <- dup004_simulate_trace(
          readings_per_day,
          participant_seed,
          innovation_sd = 3.5,
          autoregressive_coefficient = 0.94,
          circadian_amplitude = 12
        )
        rep(day_template, days)
      }
    )
    rows[[participant_index]] <- data.frame(
      patient_id = sprintf("%s_%03d", scenario_code, participant_index),
      timestamp = timestamp_origin + seq(0, by = 300, length.out = reading_count),
      glucose_mg_dl = as.numeric(glucose),
      scenario = scenario,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

dup004_inject_exact_sequences <- function(
    data,
    candidate_shift_minutes = c(60, 300, 1440),
    sequence_length = 12L) {
  required_columns <- c("patient_id", "timestamp", "glucose_mg_dl")
  missing_columns <- setdiff(required_columns, names(data))
  if (length(missing_columns)) {
    stop("Injection input is missing: ", paste(missing_columns, collapse = ", "), call. = FALSE)
  }
  candidate_shift_minutes <- as.numeric(candidate_shift_minutes)
  sequence_length <- as.integer(sequence_length)
  if (any(candidate_shift_minutes %% 5 != 0) || sequence_length < 2L) {
    stop("Injection shifts must be multiples of five minutes.", call. = FALSE)
  }

  injected <- data
  patients <- unique(as.character(injected$patient_id))
  truth_rows <- vector("list", length(patients))
  for (patient_index in seq_along(patients)) {
    patient <- patients[[patient_index]]
    shift_minutes <- candidate_shift_minutes[
      ((patient_index - 1L) %% length(candidate_shift_minutes)) + 1L
    ]
    shift_steps <- as.integer(shift_minutes / 5)
    positions <- which(injected$patient_id == patient)
    if (length(positions) < shift_steps + sequence_length + 120L) {
      stop("Participant trace is too short for the requested injection shift.", call. = FALSE)
    }
    maximum_source_start <- length(positions) - shift_steps - sequence_length + 1L
    source_start <- 60L +
      ((patient_index * 43L) %% (maximum_source_start - 60L))
    source_local <- source_start + seq_len(sequence_length) - 1L
    target_local <- source_local + shift_steps
    source_rows <- positions[source_local]
    target_rows <- positions[target_local]
    preexisting_mismatches <- sum(
      injected$glucose_mg_dl[source_rows] !=
        injected$glucose_mg_dl[target_rows]
    )
    if (preexisting_mismatches == 0L) {
      stop("Injection target already matched its source; revise the fixture seed.", call. = FALSE)
    }
    injected$glucose_mg_dl[target_rows] <-
      injected$glucose_mg_dl[source_rows]
    truth_rows[[patient_index]] <- data.frame(
      injection_id = sprintf("DUP004-INJ-%04d", patient_index),
      patient_id = patient,
      shift_minutes = shift_minutes,
      sequence_length = sequence_length,
      reference_start = injected$timestamp[source_rows[[1]]],
      reference_end = injected$timestamp[source_rows[[sequence_length]]],
      candidate_start = injected$timestamp[target_rows[[1]]],
      candidate_end = injected$timestamp[target_rows[[sequence_length]]],
      preexisting_mismatches = preexisting_mismatches,
      stringsAsFactors = FALSE
    )
  }
  list(data = injected, truth = do.call(rbind, truth_rows))
}

dup004_score_injections <- function(findings, truth) {
  scored <- truth
  scored$matching_findings <- 0L
  scored$recovered <- FALSE
  reference_start_field <- if ("maximal_reference_start" %in% names(findings)) {
    "maximal_reference_start"
  } else "reference_start"
  reference_end_field <- if ("maximal_reference_end" %in% names(findings)) {
    "maximal_reference_end"
  } else "reference_end"
  candidate_start_field <- if ("maximal_candidate_start" %in% names(findings)) {
    "maximal_candidate_start"
  } else "candidate_start"
  candidate_end_field <- if ("maximal_candidate_end" %in% names(findings)) {
    "maximal_candidate_end"
  } else "candidate_end"
  for (truth_index in seq_len(nrow(scored))) {
    candidate <- findings[
      findings$patient_id == scored$patient_id[[truth_index]] &
        findings$estimated_shift_minutes == scored$shift_minutes[[truth_index]],
      ,
      drop = FALSE
    ]
    if (!nrow(candidate)) next
    covers_truth <-
      candidate[[reference_start_field]] <= scored$reference_start[[truth_index]] &
      candidate[[reference_end_field]] >= scored$reference_end[[truth_index]] &
      candidate[[candidate_start_field]] <= scored$candidate_start[[truth_index]] &
      candidate[[candidate_end_field]] >= scored$candidate_end[[truth_index]]
    scored$matching_findings[[truth_index]] <- sum(covers_truth)
    scored$recovered[[truth_index]] <- any(covers_truth)
  }
  scored
}

dup004_summarise_scenario <- function(
    scenario,
    family_role,
    data,
    findings,
    candidate_shift_minutes = c(60, 300, 1440)) {
  participants <- length(unique(data$patient_id))
  participant_candidates <- length(unique(findings$patient_id))
  scenario_summary <- data.frame(
    scenario = scenario,
    family_role = family_role,
    participants = participants,
    records = nrow(data),
    participants_with_candidate = participant_candidates,
    participant_candidate_rate = participant_candidates / participants,
    candidate_groups = nrow(findings),
    reported_aligned_pairs = sum(findings$aligned_pair_count),
    maximal_aligned_pairs = sum(findings$maximal_aligned_pair_count),
    stringsAsFactors = FALSE
  )
  shift_rows <- lapply(candidate_shift_minutes, function(shift_minutes) {
    shift_findings <- findings[
      findings$estimated_shift_minutes == shift_minutes,
      ,
      drop = FALSE
    ]
    affected <- length(unique(shift_findings$patient_id))
    data.frame(
      scenario = scenario,
      family_role = family_role,
      shift_minutes = shift_minutes,
      participants = participants,
      participants_with_candidate = affected,
      participant_candidate_rate = affected / participants,
      candidate_groups = nrow(shift_findings),
      reported_aligned_pairs = sum(shift_findings$aligned_pair_count),
      maximal_aligned_pairs = sum(shift_findings$maximal_aligned_pair_count),
      stringsAsFactors = FALSE
    )
  })
  list(
    scenario = scenario_summary,
    shifts = do.call(rbind, shift_rows)
  )
}
