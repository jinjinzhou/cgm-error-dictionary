# PROV-003: re-running the same code and configuration on identical inputs
# must not change record counts, flags or clinical metrics.
#
# compare_run_directories() compares two output directories of the same step
# (an audit run, a cleaning run, a decision) file by file:
#   - tables (.csv, .parquet): same columns and, after sorting rows, the same
#     values; numbers within `tolerance` (checklist parameter
#     numeric_tolerance);
#   - YAML and Markdown: same content once run-specific values are removed.
# Run-specific values are run identifiers, creation times and the run's own
# output paths; they differ by design and are excluded.

PROV003_VOLATILE_COLUMNS <- c(
  "run_id", "processing_run_id", "detected_utc", "created_utc",
  "decision_id", "generated_utc", "approved_utc"
)
PROV003_VOLATILE_YAML_KEYS <- c(
  "run_id", "created_utc", "completed_utc", "generated_utc", "decision_id",
  "output_directory", "processing_run_id", "approved_utc", "source_path",
  "source_md5", "input_checksums", "started_utc", "finished_utc"
)
# Run identifiers (for example cgm-quality-audit-20261006T222606Z-2462) and
# ISO-8601 instants written by the run itself.
PROV003_RUN_ID_PATTERN <- "[A-Za-z0-9_-]+-[0-9]{8}T[0-9]{6}Z(-[0-9]+)?"
PROV003_INSTANT_PATTERN <- "[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z"

prov003_tolerance <- function(rule_by_id = NULL) {
  parameters <- rule_by_id[["PROV-003"]]$parameters %||% list()
  as.numeric(parameters$numeric_tolerance %||% 1e-6)
}

idempotence_read_table <- function(path) {
  value <- if (identical(tolower(tools::file_ext(path)), "parquet")) {
    data.table::as.data.table(arrow::read_parquet(path))
  } else {
    data.table::fread(path, na.strings = c("", "NA"), colClasses = "character")
  }
  drop <- intersect(names(value), PROV003_VOLATILE_COLUMNS)
  if (length(drop)) value[, (drop) := NULL]
  generated <- rep(FALSE, nrow(value))
  for (name in names(value)) {
    if (inherits(value[[name]], c("POSIXct", "Date"))) {
      data.table::set(value, j = name, value = format(value[[name]], tz = "UTC", usetz = TRUE))
    } else if (is.character(value[[name]])) {
      scrubbed <- gsub(PROV003_RUN_ID_PATTERN, "<run>", value[[name]])
      generated <- generated | (!is.na(scrubbed) & scrubbed != value[[name]])
      data.table::set(value, j = name, value = scrubbed)
    }
  }
  # A fingerprint of a file that a run generated (for example the cleaned
  # layer audited by the verification step) changes with its run identifier.
  for (name in intersect(names(value), c("md5", "sha256", "modified_utc", "size_bytes"))) {
    data.table::set(value, i = which(generated), j = name, value = NA_character_)
  }
  if (ncol(value)) {
    data.table::setcolorder(value, sort(names(value)))
    data.table::setorderv(value, names(value), na.last = TRUE)
  }
  value
}

idempotence_scrub <- function(value, run_strings) {
  if (is.list(value)) {
    # Configuration fingerprints are a precondition of the comparison (same
    # code and configuration), and fingerprints of generated files change
    # with run identifiers, so hashes in manifests are not compared.
    keep <- !(names(value) %in% PROV003_VOLATILE_YAML_KEYS) &
      !grepl("(^|_)(md5|sha256)$", names(value) %||% character(length(value)))
    if (is.null(names(value))) keep <- rep(TRUE, length(value))
    return(lapply(value[keep], idempotence_scrub, run_strings = run_strings))
  }
  if (is.character(value)) {
    for (s in run_strings) value <- gsub(s, "<run>", value, fixed = TRUE)
    value <- gsub(PROV003_RUN_ID_PATTERN, "<run>", value)
  }
  value
}

compare_run_directories <- function(run_a, run_b, tolerance = 1e-6) {
  run_a <- normalizePath(run_a, mustWork = TRUE)
  run_b <- normalizePath(run_b, mustWork = TRUE)
  # Nested run directories (for example a cleaning run's verification audit)
  # carry their own run identifiers; files are matched on the scrubbed path.
  list_files <- function(run) {
    files <- list.files(run, recursive = TRUE)
    stats::setNames(files, gsub(PROV003_RUN_ID_PATTERN, "<run>", files))
  }
  files_a <- list_files(run_a)
  files_b <- list_files(run_b)
  run_strings <- function(run) unique(c(run, basename(run)))
  rows <- lapply(sort(union(names(files_a), names(files_b))), function(file_name) {
    if (!file_name %in% names(files_a) || !file_name %in% names(files_b)) {
      return(data.table::data.table(file = file_name, identical = FALSE,
                                    detail = "present in only one run"))
    }
    path_a <- file.path(run_a, files_a[[file_name]])
    path_b <- file.path(run_b, files_b[[file_name]])
    extension <- tolower(tools::file_ext(file_name))
    detail <- if (extension %in% c("csv", "parquet")) {
      a <- idempotence_read_table(path_a)
      b <- idempotence_read_table(path_b)
      if (!identical(sort(names(a)), sort(names(b)))) {
        "different columns"
      } else if (nrow(a) != nrow(b)) {
        sprintf("different row counts (%d vs %d)", nrow(a), nrow(b))
      } else {
        result <- all.equal(a, b, tolerance = tolerance, check.attributes = FALSE)
        if (isTRUE(result)) NA_character_ else paste(head(result, 3), collapse = "; ")
      }
    } else if (extension %in% c("yaml", "yml")) {
      a <- idempotence_scrub(yaml::read_yaml(path_a), run_strings(run_a))
      b <- idempotence_scrub(yaml::read_yaml(path_b), run_strings(run_b))
      if (isTRUE(all.equal(a, b, tolerance = tolerance))) NA_character_ else "different content"
    } else if (extension %in% c("md", "txt")) {
      scrub_text <- function(path, run) {
        text <- readLines(path, warn = FALSE)
        for (s in run_strings(run)) text <- gsub(s, "<run>", text, fixed = TRUE)
        text <- gsub(PROV003_RUN_ID_PATTERN, "<run>", text)
        gsub(PROV003_INSTANT_PATTERN, "<time>", text)
      }
      if (identical(scrub_text(path_a, run_a), scrub_text(path_b, run_b))) NA_character_ else "different text"
    } else {
      if (identical(unname(tools::md5sum(path_a)), unname(tools::md5sum(path_b)))) NA_character_ else "different bytes"
    }
    data.table::data.table(file = file_name, identical = is.na(detail),
                           detail = detail %||% NA_character_)
  })
  data.table::rbindlist(rows)
}
