#!/usr/bin/env Rscript

# Footer-only readiness check for a full partitioned CGM quality audit. This
# script does not read record values, create participant partitions, or write
# patient-level outputs. It inventories Parquet metadata, validates the profile,
# estimates working storage, and records unresolved safety decisions.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(yaml)
})

main <- function() {
  script_argument <- grep("^--file=", commandArgs(), value = TRUE)
  script_path <- sub("^--file=", "", script_argument[[1]])
  analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
  source(file.path(analysis_root, "R", "cgm_workflow.R"))
  source(file.path(analysis_root, "R", "cgm_device_profiles.R"))

  arguments <- commandArgs(trailingOnly = TRUE)
  if (!length(arguments)) {
    stop(
      "Usage: Rscript preflight_cgm_quality_audit.R DATASET_PROFILE.yaml [ANALYSIS_CONFIG.yaml]",
      call. = FALSE
    )
  }

  dataset_profile_path <- normalizePath(arguments[[1]], mustWork = TRUE)
  config_path <- if (length(arguments) >= 2L) {
    normalizePath(arguments[[2]], mustWork = TRUE)
  } else {
    file.path(analysis_root, "config", "analysis_config.yaml")
  }

  config <- read_analysis_config(config_path)
  checklist <- read_quality_checklist(config)
  contract <- read_data_contract(config)
  validate_quality_checklist(checklist)
  validate_data_contract(contract)
  device_registry <- read_device_profile_registry(config)
  validate_device_profile_registry(device_registry, checklist)
  profiles_path <- resolve_config_path(
    config$project$profiles_path,
    config$.config_path,
    must_work = TRUE
  )
  profiles <- yaml::read_yaml(profiles_path)
  dataset_profile <- yaml::read_yaml(dataset_profile_path)

  scalar_text <- function(value, field) {
    if (length(value) != 1L || is.na(value) ||
        !nzchar(trimws(as.character(value)))) {
      stop(
        "Dataset profile field `", field,
        "` must contain one nonempty value.",
        call. = FALSE
      )
    }
    as.character(value)
  }

  positive_number <- function(value, fallback, field, integer = FALSE) {
    result <- suppressWarnings(as.numeric(value %||% fallback))
    if (length(result) != 1L || !is.finite(result) || result <= 0) {
      stop(field, " must be one positive number.", call. = FALSE)
    }
    if (integer) result <- as.integer(result)
    result
  }

  resolve_user_path <- function(path, base_file, must_work = FALSE) {
    candidate <- if (is_absolute_path(path)) {
      path
    } else {
      file.path(dirname(base_file), path)
    }
    normalizePath(candidate, mustWork = must_work)
  }

  path_is_inside <- function(candidate, parent) {
    candidate <- normalize_candidate_path(candidate)
    parent <- normalize_candidate_path(parent)
    identical(candidate, parent) || startsWith(candidate, paste0(parent, "/"))
  }

  format_bytes <- function(bytes) {
    if (!is.finite(bytes)) return("unavailable")
    units <- c("B", "KiB", "MiB", "GiB", "TiB")
    unit_index <- min(length(units), floor(log(max(bytes, 1), 1024)) + 1L)
    sprintf("%.2f %s", bytes / 1024^(unit_index - 1L), units[[unit_index]])
  }

  disk_available_bytes <- function(path) {
    if (identical(.Platform$OS.type, "windows")) {
      # df is unavailable on Windows; ask PowerShell for the drive's free
      # bytes. Any failure still returns NA, which keeps the fail-safe
      # "confirm capacity" review behavior.
      drive_letter <- substr(normalizePath(path, mustWork = FALSE), 1L, 1L)
      if (!grepl("^[A-Za-z]$", drive_letter)) return(NA_real_)
      output <- tryCatch(
        system2(
          "powershell",
          c(
            "-NoProfile", "-Command",
            sprintf("(Get-PSDrive -Name '%s').Free", drive_letter)
          ),
          stdout = TRUE, stderr = FALSE
        ),
        error = function(error) character()
      )
      value <- suppressWarnings(as.numeric(trimws(paste(output, collapse = ""))))
      if (length(value) == 1L && is.finite(value)) return(value)
      return(NA_real_)
    }
    output <- tryCatch(
      system2("df", c("-Pk", shQuote(path)), stdout = TRUE, stderr = FALSE),
      error = function(error) character()
    )
    if (length(output) < 2L) return(NA_real_)
    fields <- strsplit(trimws(tail(output, 1L)), "[[:space:]]+")[[1]]
    if (length(fields) < 4L) return(NA_real_)
    suppressWarnings(as.numeric(fields[[4L]]) * 1024)
  }

  required_profile_fields <- c(
    "project", "input", "columns", "time", "device", "glucose_unit",
    "profile", "mode", "output_directory"
  )
  missing_profile_fields <- setdiff(required_profile_fields, names(dataset_profile))
  if (length(missing_profile_fields)) {
    stop(
      "Dataset profile is missing: ",
      paste(missing_profile_fields, collapse = ", "),
      call. = FALSE
    )
  }
  required_column_mappings <- c("patient_id", "timestamp", "glucose")
  missing_column_mappings <- setdiff(
    required_column_mappings,
    names(dataset_profile$columns)
  )
  if (length(missing_column_mappings)) {
    stop(
      "Dataset profile is missing column mappings: ",
      paste(missing_column_mappings, collapse = ", "),
      call. = FALSE
    )
  }

  dataset_profile$project <- scalar_text(dataset_profile$project, "project")
  dataset_profile$input$path <- scalar_text(
    dataset_profile$input$path,
    "input.path"
  )
  dataset_profile$input$format <- scalar_text(
    dataset_profile$input$format,
    "input.format"
  )
  dataset_profile$profile <- scalar_text(dataset_profile$profile, "profile")
  dataset_profile$mode <- scalar_text(dataset_profile$mode, "mode")
  dataset_profile$output_directory <- scalar_text(
    dataset_profile$output_directory,
    "output_directory"
  )
  dataset_profile$time$timezone <- scalar_text(
    dataset_profile$time$timezone,
    "time.timezone"
  )
  dataset_profile$time$timestamp_semantics <- scalar_text(
    dataset_profile$time$timestamp_semantics,
    "time.timestamp_semantics"
  )
  dataset_profile$device$profile_id <- scalar_text(
    dataset_profile$device$profile_id,
    "device.profile_id"
  )
  dataset_profile$columns <- lapply(
    names(dataset_profile$columns),
    function(column_name) {
      scalar_text(
        dataset_profile$columns[[column_name]],
        paste0("columns.", column_name)
      )
    }
  ) |>
    stats::setNames(names(dataset_profile$columns))

  if (anyDuplicated(unlist(dataset_profile$columns, use.names = FALSE))) {
    stop("Each source column may map to only one canonical field.", call. = FALSE)
  }
  if (!identical(tolower(dataset_profile$input$format), "parquet")) {
    stop("The full-scale preflight currently supports Parquet input only.", call. = FALSE)
  }
  if (!identical(dataset_profile$mode, "audit_only")) {
    stop("The full-scale preflight requires mode: audit_only.", call. = FALSE)
  }
  if (!dataset_profile$profile %in% names(profiles$profiles)) {
    stop("Unknown quality profile: ", dataset_profile$profile, call. = FALSE)
  }
  device_profile <- resolve_device_profile(dataset_profile, device_registry)

  engine <- tolower(as.character(
    dataset_profile$execution$engine %||% "partitioned_hash"
  ))
  batch_size <- positive_number(
    dataset_profile$execution$batch_size,
    500000,
    "execution.batch_size",
    integer = TRUE
  )
  max_rows_per_bucket <- positive_number(
    dataset_profile$execution$max_rows_per_bucket %||%
      dataset_profile$execution$max_rows_in_memory,
    5000000,
    "execution.max_rows_per_bucket"
  )
  staging_storage_multiplier <- positive_number(
    dataset_profile$execution$staging_storage_multiplier,
    3,
    "execution.staging_storage_multiplier"
  )
  output_storage_multiplier <- positive_number(
    dataset_profile$execution$output_storage_multiplier,
    1,
    "execution.output_storage_multiplier"
  )
  input_fingerprint_method <- tolower(as.character(
    dataset_profile$execution$input_fingerprint %||% "metadata"
  ))
  if (!input_fingerprint_method %in% c("metadata", "md5")) {
    stop("execution.input_fingerprint must be metadata or md5.", call. = FALSE)
  }

  input_path <- resolve_user_path(
    dataset_profile$input$path,
    dataset_profile_path,
    must_work = TRUE
  )
  base_output_directory <- resolve_user_path(
    dataset_profile$output_directory,
    dataset_profile_path,
    must_work = FALSE
  )
  if (dir.exists(input_path) && path_is_inside(base_output_directory, input_path)) {
    stop(
      "The output directory must not equal or sit inside the input directory.",
      call. = FALSE
    )
  }
  dir.create(base_output_directory, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(base_output_directory)) {
    stop("The output directory could not be created.", call. = FALSE)
  }

  run_id <- paste0(
    "cgm-quality-preflight-",
    format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"),
    "-", Sys.getpid()
  )
  output_directory <- file.path(base_output_directory, run_id)
  dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

  input_files <- if (dir.exists(input_path)) {
    sort(list.files(
      input_path,
      pattern = "[.]parquet$",
      full.names = TRUE,
      recursive = TRUE
    ))
  } else {
    input_path
  }
  if (!length(input_files) || any(!file.exists(input_files))) {
    stop("No readable Parquet input files were found.", call. = FALSE)
  }

  required_source_columns <- unlist(
    dataset_profile$columns[required_column_mappings],
    use.names = FALSE
  )
  schema_results <- lapply(seq_along(input_files), function(file_index) {
    path <- input_files[[file_index]]
    tryCatch({
      reader <- arrow::ParquetFileReader$create(path)
      schema <- reader$GetSchema()
      list(
        file_index = file_index,
        path = path,
        rows = as.numeric(reader$num_rows),
        schema = schema,
        schema_text = paste(capture.output(print(schema)), collapse = " | "),
        missing_columns = setdiff(required_source_columns, names(schema)),
        error = NULL
      )
    }, error = function(error) list(
      file_index = file_index,
      path = path,
      rows = NA_real_,
      schema = NULL,
      schema_text = NA_character_,
      missing_columns = required_source_columns,
      error = conditionMessage(error)
    ))
  })

  input_info <- file.info(input_files)
  relative_paths <- if (dir.exists(input_path)) {
    substring(
      normalizePath(input_files),
      nchar(normalizePath(input_path)) + 2L
    )
  } else {
    basename(input_files)
  }
  file_summary <- data.table(
    file_order = seq_along(input_files),
    source_file_relative = relative_paths,
    parquet_rows = vapply(schema_results, `[[`, numeric(1), "rows"),
    size_bytes = as.numeric(input_info$size),
    modified_utc = format(
      input_info$mtime,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    schema_variant = match(
      vapply(schema_results, `[[`, character(1), "schema_text"),
      unique(vapply(schema_results, `[[`, character(1), "schema_text"))
    ),
    missing_required_columns = vapply(
      schema_results,
      function(result) paste(result$missing_columns, collapse = ";"),
      character(1)
    ),
    footer_error = vapply(
      schema_results,
      function(result) result$error %||% "",
      character(1)
    )
  )
  fwrite(file_summary, file.path(output_directory, "input_file_footer_summary.csv"))

  readable <- !nzchar(file_summary$footer_error)
  schema_variant_table <- file_summary[readable, .(
    file_count = .N,
    parquet_rows = sum(parquet_rows)
  ), by = schema_variant]
  schema_text_by_variant <- unique(data.table(
    schema_variant = file_summary$schema_variant[readable],
    schema_text = vapply(
      schema_results[readable],
      `[[`,
      character(1),
      "schema_text"
    )
  ))
  schema_variant_table <- merge(
    schema_variant_table,
    schema_text_by_variant,
    by = "schema_variant",
    all.x = TRUE,
    sort = TRUE
  )
  fwrite(schema_variant_table, file.path(output_directory, "schema_variants.csv"))

  total_rows <- sum(file_summary$parquet_rows, na.rm = TRUE)
  compressed_input_bytes <- sum(file_summary$size_bytes, na.rm = TRUE)
  recommended_estimate <- if (total_rows > 0) {
    max(16, ceiling(1.5 * total_rows / max_rows_per_bucket))
  } else {
    NA_real_
  }
  recommended_hash_buckets <- if (is.finite(recommended_estimate)) {
    2^ceiling(log(recommended_estimate, base = 2))
  } else {
    NA_real_
  }
  requested_hash_buckets <- dataset_profile$execution$hash_buckets
  selected_hash_buckets <- if (is.null(requested_hash_buckets)) {
    recommended_hash_buckets
  } else {
    positive_number(
      requested_hash_buckets,
      recommended_hash_buckets,
      "execution.hash_buckets",
      integer = TRUE
    )
  }

  required_storage_bytes <- compressed_input_bytes *
    (staging_storage_multiplier + output_storage_multiplier)
  available_storage_bytes <- disk_available_bytes(output_directory)

  blockers <- character()
  reviews <- character()
  advisories <- character()
  if (!identical(engine, "partitioned_hash")) {
    blockers <- c(
      blockers,
      "A full-scale audit requires execution.engine: partitioned_hash."
    )
  }
  unreadable_count <- sum(!readable)
  missing_schema_count <- sum(nzchar(file_summary$missing_required_columns))
  if (unreadable_count > 0) {
    blockers <- c(blockers, sprintf(
      "%d Parquet file(s) have unreadable footers.",
      unreadable_count
    ))
  }
  if (missing_schema_count > 0) {
    blockers <- c(blockers, sprintf(
      "%d Parquet file(s) lack one or more required mapped columns.",
      missing_schema_count
    ))
  }
  if (total_rows <= 0) {
    blockers <- c(blockers, "The Parquet footers report no rows.")
  }
  if (!is.finite(selected_hash_buckets) || selected_hash_buckets > 4096) {
    blockers <- c(
      blockers,
      "The calculated hash-bucket count exceeds 4,096; a database-backed adapter is required."
    )
  }
  if (is.finite(available_storage_bytes) &&
      available_storage_bytes < required_storage_bytes) {
    blockers <- c(blockers, sprintf(
      "Available storage (%s) is below the conservative preflight reserve (%s).",
      format_bytes(available_storage_bytes),
      format_bytes(required_storage_bytes)
    ))
  }
  if (!is.finite(available_storage_bytes)) {
    reviews <- c(
      reviews,
      "Available storage could not be measured; confirm capacity before the full audit."
    )
  }
  if (!isTRUE(dataset_profile$execution$protected_output_confirmed)) {
    reviews <- c(
      reviews,
      "The analyst has not confirmed that the output directory is access-controlled for identifiable data."
    )
  }
  if (isTRUE(dataset_profile$execution$keep_staging)) {
    reviews <- c(
      reviews,
      "Temporary participant partitions are configured for retention; justify and protect them or set keep_staging: false."
    )
  }
  if (nrow(schema_variant_table) > 1L) {
    reviews <- c(reviews, sprintf(
      "%d Parquet schema variants were found; review schema_variants.csv before running.",
      nrow(schema_variant_table)
    ))
  }
  if (!is.null(requested_hash_buckets) &&
      is.finite(recommended_hash_buckets) &&
      selected_hash_buckets < recommended_hash_buckets) {
    reviews <- c(reviews, sprintf(
      "The requested %d hash buckets are below the preflight recommendation of %d.",
      selected_hash_buckets,
      recommended_hash_buckets
    ))
  }
  if (tolower(dataset_profile$time$timezone) == "unknown" ||
      tolower(dataset_profile$time$timestamp_semantics) == "unknown") {
    advisories <- c(
      advisories,
      "Timezone or timestamp semantics remain unknown; this does not prevent a structural audit, but time-sensitive rules and claims must stay scope-limited until resolved."
    )
  }
  if (identical(device_profile$verification_status, "unverified")) {
    advisories <- c(
      advisories,
      paste0(
        "Device profile `", device_profile$id,
        "` is unverified; VALUE-003, VALUE-004, COMPLETE-001, and ANALYSIS-003 will be reported as not executed while structural checks continue."
      )
    )
  }
  if (input_fingerprint_method != "md5") {
    advisories <- c(
      advisories,
      "Metadata fingerprinting is acceptable for exploration; use MD5 for an archived publication run."
    )
  }
  advisories <- c(
    advisories,
    paste0(
      "The storage reserve is a planning heuristic (",
      staging_storage_multiplier,
      "x compressed input for staging plus ",
      output_storage_multiplier,
      "x for outputs), not a guarantee of final issue-log size."
    ),
    "Footer preflight cannot reveal participant imbalance; the full engine still stops rather than samples if a bucket exceeds its declared row limit."
  )

  status <- if (length(blockers)) {
    "blocked"
  } else if (length(reviews)) {
    "review_required"
  } else {
    "ready"
  }
  completed_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  summary <- list(
    run_id = run_id,
    completed_utc = completed_utc,
    status = status,
    method = "Parquet footer and filesystem metadata only; no record values read",
    sampling_used = FALSE,
    record_values_read = FALSE,
    participant_identifiers_read = FALSE,
    device = device_profile_manifest(device_profile),
    versions = list(
      device_profile_registry = device_registry$device_profile_registry$version,
      preflight_runner = "0.2.0"
    ),
    checksums = list(
      dataset_profile_md5 = unname(tools::md5sum(dataset_profile_path)),
      device_profiles_md5 = unname(tools::md5sum(
        device_registry$.registry_path
      ))
    ),
    input = list(
      parquet_file_count = length(input_files),
      readable_footer_count = sum(readable),
      exact_footer_row_count = total_rows,
      compressed_input_bytes = compressed_input_bytes,
      compressed_input_human = format_bytes(compressed_input_bytes),
      schema_variant_count = nrow(schema_variant_table),
      files_missing_required_columns = missing_schema_count
    ),
    execution = list(
      engine = engine,
      batch_size = batch_size,
      max_rows_per_bucket = max_rows_per_bucket,
      selected_hash_buckets = selected_hash_buckets,
      recommended_hash_buckets = recommended_hash_buckets,
      keep_staging = isTRUE(dataset_profile$execution$keep_staging),
      protected_output_confirmed = isTRUE(
        dataset_profile$execution$protected_output_confirmed
      ),
      staging_location = "inside each protected audit run directory",
      input_fingerprint = input_fingerprint_method
    ),
    storage = list(
      staging_storage_multiplier = staging_storage_multiplier,
      output_storage_multiplier = output_storage_multiplier,
      conservative_reserve_bytes = required_storage_bytes,
      conservative_reserve_human = format_bytes(required_storage_bytes),
      available_bytes = available_storage_bytes,
      available_human = format_bytes(available_storage_bytes),
      gate_passed = is.finite(available_storage_bytes) &&
        available_storage_bytes >= required_storage_bytes
    ),
    blockers = as.list(blockers),
    review_items = as.list(reviews),
    advisories = as.list(advisories),
    outputs = list(
      file_footer_summary = "input_file_footer_summary.csv",
      schema_variants = "schema_variants.csv",
      report = "preflight_report.md"
    )
  )
  yaml::write_yaml(summary, file.path(output_directory, "preflight_summary.yaml"))

  bullet_lines <- function(values, empty_text) {
    if (!length(values)) return(paste0("- ", empty_text))
    paste0("- ", values)
  }
  report_lines <- c(
    "# CGM full-audit preflight",
    "",
    paste0("**Status:** `", status, "`"),
    "",
    paste0("**Completed:** ", completed_utc),
    "",
    "This check inspected Parquet footers and filesystem metadata only. It did not read glucose values or participant identifiers and did not create patient-level files.",
    "",
    "## Dataset inventory",
    "",
    paste0("- Parquet files: ", length(input_files)),
    paste0("- Exact rows reported by footers: ", format(total_rows, big.mark = ",", scientific = FALSE)),
    paste0("- Compressed input size: ", format_bytes(compressed_input_bytes)),
    paste0("- Schema variants: ", nrow(schema_variant_table)),
    paste0("- Selected hash buckets: ", selected_hash_buckets),
    paste0(
      "- Device profile: `", device_profile$id, "` (`",
      device_profile$verification_status, "`)"
    ),
    "",
    "## Storage planning",
    "",
    paste0("- Conservative reserve: ", format_bytes(required_storage_bytes)),
    paste0("- Available at output location: ", format_bytes(available_storage_bytes)),
    "- The reserve is a heuristic, not a guarantee; a very large issue log can require more space.",
    "",
    "## Blocking items",
    "",
    bullet_lines(blockers, "None."),
    "",
    "## Items requiring analyst review",
    "",
    bullet_lines(reviews, "None."),
    "",
    "## Advisories",
    "",
    bullet_lines(advisories, "None."),
    "",
    "## Decision",
    "",
    if (status == "ready") {
      "The metadata checks are ready for a protected full audit. The full engine retains its stop-without-sampling safeguards."
    } else if (status == "review_required") {
      "Resolve the review items and rerun this preflight before starting the protected full audit."
    } else {
      "Do not start the full audit until every blocking item is resolved and the preflight is rerun."
    }
  )
  writeLines(report_lines, file.path(output_directory, "preflight_report.md"))
  yaml::write_yaml(
    list(run_id = run_id, status = status, output_directory = output_directory),
    file.path(base_output_directory, "latest_preflight.yaml")
  )

  message("CGM full-audit preflight completed")
  message("Status: ", status)
  message("Files: ", length(input_files))
  message("Rows from footers: ", format(total_rows, big.mark = ","))
  message("Output directory: ", output_directory)
  if (status == "blocked") quit(save = "no", status = 2L)
}

main()
