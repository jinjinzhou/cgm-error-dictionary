#!/usr/bin/env Rscript

# Step 2 of the agent-guided workflow (docs/AGENT_WORKFLOW.md): describe the
# shape of each column of a CGM Parquet source, so that the intake can be
# filled in without anyone reading individual records.
#
# Usage:
#   Rscript analysis/scripts/describe_cgm_source.R PROJECT_DIR [--input PATH] [--max-rows N]
#
# The input is --input, else the intake's input_path answer, else the
# .parquet files directly in PROJECT_DIR. At most --max-rows rows (default
# 1,000,000) are read, from the first files in name order; the row count
# comes from the file footers.
#
# Writes PROJECT_DIR/source_description.yaml. Per column: type, share
# missing, number of distinct values as a band, and
#   numbers (or text that is mostly numbers): 1st, 50th, 99th percentiles
#   dates and times written as text: the shapes, digits shown as 9
#   short codes without digits (for example Low, High): the codes that
#     appear at least min_cell times, with counts
# Never written: values of columns that look like identifiers, values of
# numeric columns that look like times (by name, or seconds or milliseconds
# since 1970), any single value or timestamp, any count from 1 to
# min_cell - 1, and any count that would reveal one by subtraction.
#
# What is printed depends on PROJECT_DIR/agent_access.yaml: at level none,
# only the name of the file to open; otherwise the description itself.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "agent_view.R"))
suppressPackageStartupMessages({library(arrow); library(data.table)})

parsed <- parse_agent_arguments(commandArgs(trailingOnly = TRUE), c("--input", "--max-rows"))
positional <- parsed$positional
if (length(positional) != 1L) {
  stop("Usage: Rscript analysis/scripts/describe_cgm_source.R PROJECT_DIR [--input PATH] [--max-rows N]",
       call. = FALSE)
}
project_dir <- normalizePath(path.expand(positional[[1]]), mustWork = TRUE)
max_rows <- as.numeric(parsed$options[["max-rows"]] %||% "1000000")
access <- read_agent_access(project_dir)
stop_unless_ai_use_allowed(access, "describe_cgm_source")
min_cell <- access$min_cell

# --- Locate the input -------------------------------------------------------
input <- parsed$options[["input"]]
if (is.null(input)) {
  intake_path <- file.path(project_dir, "analyst_intake.csv")
  if (file.exists(intake_path)) {
    intake <- utils::read.csv(intake_path, stringsAsFactors = FALSE)
    answer <- trimws(intake$answer[intake$field == "input_path"])
    if (length(answer) && nzchar(answer)) input <- answer
  }
}
if (!is.null(input) && !grepl("^(/|~|[A-Za-z]:)", input)) input <- file.path(project_dir, input)
files <- if (is.null(input)) {
  list.files(project_dir, pattern = "[.]parquet$", full.names = TRUE)
} else if (dir.exists(path.expand(input))) {
  sort(list.files(path.expand(input), pattern = "[.]parquet$", full.names = TRUE, recursive = TRUE))
} else path.expand(input)
files <- files[file.exists(files)]
if (!length(files)) {
  emit(c(agent_header(access, "Source description"),
         "No Parquet file found. Put the data in the project folder, or give --input PATH."))
  quit(save = "no", status = 1L)
}

total_rows <- sum(vapply(files, function(f) {
  as.numeric(arrow::ParquetFileReader$create(f)$num_rows)
}, numeric(1)))
parts <- list(); taken <- 0
for (f in files) {
  if (taken >= max_rows) break
  part <- as.data.table(arrow::read_parquet(f))
  if (nrow(part) > max_rows - taken) part <- part[seq_len(max_rows - taken)]
  parts[[length(parts) + 1L]] <- part
  taken <- taken + nrow(part)
}
data <- rbindlist(parts, use.names = TRUE, fill = TRUE)
rm(parts)

# --- Describe each column ---------------------------------------------------
distinct_band <- function(n) {
  if (n <= 0) "0" else if (n <= 1) "1" else if (n <= 10) "2-10" else if (n <= 100) "11-100" else
    if (n <= 10000) "101-10,000" else "more than 10,000"
}
quantiles <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < min_cell) return("suppressed (fewer than min_cell values)")
  q <- stats::quantile(x, c(0.01, 0.5, 0.99), names = FALSE, type = 7)
  list(p1 = round(q[[1]], 1), p50 = round(q[[2]], 1), p99 = round(q[[3]], 1))
}
date_pattern <- "^\\s*[0-9]{1,4}[-/.][0-9]{1,2}[-/.][0-9]{1,4}"
# n_rows: all rows the values come from, missing ones included, so that
# what is not shown (missing values among it) cannot be worked out.
code_table <- function(values, n_rows) {
  values <- values[!is.na(values) & nzchar(trimws(values))]
  counts <- sort(table(values), decreasing = TRUE)
  showable <- names(counts)[is_showable_code(names(counts)) & counts >= min_cell]
  remainder <- n_rows - sum(counts[showable])
  shown <- stats::setNames(
    as.list(suppress_parts_of_total(as.numeric(counts[showable]), min_cell, remainder)), showable)
  list(codes = shown, other_distinct_values_not_shown = distinct_band(length(counts) - length(showable)))
}

# The share of missing values, unless it would reveal a count from 1 to
# min_cell - 1 of missing or of present values.
missing_share <- function(missing, n) {
  suppress_share(sum(missing), n, min_cell, "values missing")
}
# The rows a reader cannot account for: when the missing share is printed
# as a number, the missing rows can be worked out from it, so only the
# present values count; when it is withheld, all rows do.
rows_unseen <- function(out, n, present) {
  if (is.numeric(out$missing_share)) length(present) else n
}
time_like_numbers <- function(name, x) {
  looks_like_time_column(name) || looks_like_epoch_times(x)
}
time_note <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  scale <- if (!length(x)) "" else if (stats::median(x) >= 1e11) "; their size suggests milliseconds since 1970" else
    if (stats::median(x) >= 1e8) "; their size suggests seconds since 1970" else ""
  paste0("numbers that look like times", scale, "; values not shown")
}

describe_column <- function(name, x) {
  n <- length(x)
  out <- list(
    name = name,
    type = paste(class(x), collapse = "/"),
    missing_share = missing_share(is.na(x) | (is.character(x) & !nzchar(trimws(x))), n),
    distinct_values = distinct_band(data.table::uniqueN(x[!is.na(x)]))
  )
  id_like <- looks_like_identifier_column(name)
  if (inherits(x, "POSIXct")) {
    out$content <- "date-time"
    out$time_zone_attribute <- attr(x, "tzone") %||% ""
    return(out)
  }
  if (inherits(x, "Date")) { out$content <- "date"; return(out) }
  if (is.numeric(x)) {
    if (id_like) { out$content <- "numbers; the name suggests an identifier, values not shown"; return(out) }
    if (time_like_numbers(name, x)) { out$content <- time_note(x); return(out) }
    out$content <- "numbers"
    out$quantiles <- quantiles(as.numeric(x))
    finite <- x[is.finite(x)]
    out$share_whole_numbers <- suppress_share(sum(finite == round(finite)), length(finite), min_cell,
                                              "values whole numbers")
    return(out)
  }
  if (is.logical(x)) { out$content <- "true/false"; return(out) }
  x <- as.character(x)
  present <- x[!is.na(x) & nzchar(trimws(x))]
  if (!length(present)) { out$content <- "empty"; return(out) }
  if (id_like) {
    out$content <- "text; the name suggests an identifier, values not shown"
    out$shapes_not_shown <- TRUE
    return(out)
  }
  as_number <- suppressWarnings(as.numeric(present))
  date_share <- mean(grepl(date_pattern, present))
  if (date_share >= 0.5) {
    shapes <- sort(table(text_shape(present)), decreasing = TRUE)
    top <- head(shapes, 5L)
    out$content <- "dates or times written as text"
    out$shapes <- stats::setNames(
      as.list(suppress_parts_of_total(as.numeric(top), min_cell, rows_unseen(out, n, present) - sum(top))), names(top))
    out$has_offset_or_zone <- any(grepl("(Z|[+-][0-9]{2}:?[0-9]{2}|UTC)\\s*$", present))
    out$has_am_pm <- any(grepl("[AaPp][Mm]\\s*$", present))
    return(out)
  }
  if (mean(!is.na(as_number)) >= 0.5) {
    if (time_like_numbers(name, as_number)) {
      out$content <- paste("text that is mostly", time_note(as_number))
      return(out)
    }
    out$content <- "text that is mostly numbers"
    out$quantiles <- quantiles(as_number)
    out$non_numeric <- code_table(present[is.na(as_number)], rows_unseen(out, n, present))
    return(out)
  }
  if (data.table::uniqueN(present) <= 20L) {
    out$content <- "short text codes"
    out$values <- code_table(present, rows_unseen(out, n, present))
    return(out)
  }
  out$content <- "text with many different values; values not shown"
  out
}

description <- list(
  source_description = list(
    created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    files = suppress_count(length(files), min_cell),
    rows_in_files = suppress_count(total_rows, min_cell),
    rows_described = suppress_count(nrow(data), min_cell),
    min_cell = min_cell,
    note = paste(
      "Shapes only: no identifier, single value or timestamp, and no count",
      "from 1 to min_cell - 1, shown or worked out; such counts are shown as",
      "a band or withheld. Counts and percentiles are from the rows described."
    ),
    columns = lapply(names(data), function(name) describe_column(name, data[[name]]))
  )
)
output_path <- file.path(project_dir, "source_description.yaml")
yaml::write_yaml(description, output_path)

if (agent_may_see_summaries(access)) {
  emit(c(agent_header(access, "Source description"), paste0("Written: ", output_path), "",
         yaml::as.yaml(description)))
} else {
  emit(c(agent_header(access, "Source description"),
         paste0("Written: ", output_path),
         "Open it yourself to fill in the intake; the agent can explain each field."))
}
