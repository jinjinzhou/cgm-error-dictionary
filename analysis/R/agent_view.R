# What a coding agent (Claude Code, Codex) may be shown about a project's
# data. Every script that an agent runs on a project prints through these
# functions, so the boundary is kept in one place.
#
# A project folder holds agent_access.yaml, written by init_cgm_project.R:
#
#   agent_access:
#     ai_use: unconfirmed  # unconfirmed | allowed | not_allowed
#     level: none          # none | summaries | records
#     dataset_type: real   # real | synthetic
#     confirmed_by: ""     # who confirmed that summaries may be shown
#     confirmed_on: ""
#     min_cell: 11         # counts from 1 to min_cell - 1 are not shown
#
# none       nothing derived from the data: scripts say only that they
#            finished, the exit status, and which file to open
# summaries  shapes and counts, counts below min_cell suppressed, no
#            identifiers, no single timestamp or value; needs confirmed_by
# records    everything, including example cases; synthetic data only
#
# ai_use comes first. Even at level none, an AI service sees the column
# names, paths and answers the user gives it, so the agent works on a
# project only when the user has set ai_use: allowed (the data steward or
# the data use terms permit this AI service with these data), synthetic
# data included. Otherwise every agent script stops before reading
# anything, and the user follows docs/RUN_ON_YOUR_DATA.md instead.
#
# A level the file does not justify is lowered, never raised: summaries
# without confirmed_by becomes none, and records on real data becomes
# summaries if confirmed, otherwise none. A missing or unreadable file is
# level none.

AGENT_ACCESS_FILE <- "agent_access.yaml"
AGENT_ACCESS_LEVELS <- c("none", "summaries", "records")

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

agent_access_template <- function() {
  list(agent_access = list(
    ai_use = "unconfirmed",
    level = "none",
    dataset_type = "real",
    confirmed_by = "",
    confirmed_on = "",
    min_cell = 11L
  ))
}

read_agent_access <- function(project_dir) {
  path <- file.path(project_dir, AGENT_ACCESS_FILE)
  fallback <- function(note) {
    access <- agent_access_template()$agent_access
    access$note <- note
    access$requested_level <- "none"
    access$ai_use_allowed <- FALSE
    access
  }
  if (!file.exists(path)) {
    return(fallback(paste0("No ", AGENT_ACCESS_FILE, " in the project folder; level none.")))
  }
  raw <- tryCatch(yaml::read_yaml(path)$agent_access, error = function(e) NULL)
  if (!is.list(raw)) {
    return(fallback(paste0(AGENT_ACCESS_FILE, " could not be read; level none.")))
  }
  requested <- tolower(as.character(raw$level %||% "none"))[[1]]
  if (!requested %in% AGENT_ACCESS_LEVELS) requested <- "none"
  dataset_type <- tolower(as.character(raw$dataset_type %||% "real"))[[1]]
  ai_use <- tolower(trimws(as.character(raw$ai_use %||% "unconfirmed")[[1]]))
  if (!ai_use %in% c("unconfirmed", "allowed", "not_allowed")) ai_use <- "unconfirmed"
  confirmed <- nzchar(trimws(as.character(raw$confirmed_by %||% "")[[1]]))
  min_cell <- suppressWarnings(as.integer(raw$min_cell %||% 11L)[[1]])
  if (is.na(min_cell) || min_cell < 1L) min_cell <- 11L

  level <- requested
  note <- character()
  if (identical(level, "records") && !identical(dataset_type, "synthetic")) {
    level <- if (confirmed) "summaries" else "none"
    note <- c(note, paste0(
      "Level records is allowed for synthetic data only; lowered to ", level, "."
    ))
  }
  if (identical(level, "summaries") && !confirmed) {
    level <- "none"
    note <- c(note, paste0(
      "Level summaries needs confirmed_by (who confirmed that summaries of ",
      "these data may be shown to the AI service); lowered to none."
    ))
  }
  list(
    level = level,
    requested_level = requested,
    dataset_type = dataset_type,
    ai_use = ai_use,
    ai_use_allowed = identical(ai_use, "allowed"),
    confirmed_by = as.character(raw$confirmed_by %||% ""),
    confirmed_on = as.character(raw$confirmed_on %||% ""),
    min_cell = min_cell,
    note = paste(note, collapse = " ")
  )
}

agent_may_see_summaries <- function(access) access$level %in% c("summaries", "records")
agent_may_see_records <- function(access) identical(access$level, "records")

# A count as it may be shown: 0 stays 0, 1 to min_cell - 1 becomes a band,
# missing stays "NA". Vectorized.
suppress_count <- function(x, min_cell = 11L) {
  x <- suppressWarnings(as.numeric(x))
  out <- ifelse(
    is.na(x), "NA",
    ifelse(x == 0, "0",
      ifelse(x < min_cell, paste0("1-", min_cell - 1L),
        format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
      )
    )
  )
  unname(out)
}

# Counts that are parts of a total the reader also sees (the bands of one
# table, say, next to their sum). Every count from 1 to min_cell - 1 is
# withheld; then, if the withheld counts, plus the part of the total that is
# not listed (remainder), add up to 1 to min_cell - 1, the smallest shown
# counts are withheld too, until they add up to min_cell or more. All
# withheld counts carry the same label, "withheld", so that the reader
# cannot tell a small count from a large one withheld with it, and no
# withheld count can be worked out by subtraction.
# With hide_total = TRUE (the total itself is withheld), counts are withheld
# until their sum reaches min_cell even when none is small, so that the
# total cannot be rebuilt from the shown counts.
suppress_parts_of_total <- function(counts, min_cell = 11L, remainder = 0, hide_total = FALSE) {
  counts <- suppressWarnings(as.numeric(counts))
  counts[is.na(counts)] <- 0
  small <- counts > 0 & counts < min_cell
  hidden <- small
  hidden_sum <- sum(counts[hidden]) + remainder
  while (hidden_sum < min_cell && (hidden_sum > 0 || hide_total)) {
    candidates <- which(!hidden & counts > 0)
    if (!length(candidates)) break
    j <- candidates[which.min(counts[candidates])]
    hidden[[j]] <- TRUE
    hidden_sum <- hidden_sum + counts[[j]]
  }
  out <- suppress_count(counts, min_cell)
  out[hidden] <- "withheld"
  out
}

# Findings, readings and participants of one entry are printed side by
# side; the difference of two of them is itself a count (findings minus
# participants, for example, counts the extra findings of participants with
# more than one). TRUE when such a difference is from 1 to min_cell - 1, so
# that the findings and readings (and their percentage) must be withheld.
counts_too_close <- function(findings, readings, participants, min_cell = 11L) {
  close <- function(a, b) { d <- abs(a - b); !is.na(d) & d > 0 & d < min_cell }
  close(findings, participants) | close(readings, participants) | close(findings, readings)
}

# A share of n, unless the count behind it, or the rest of n, is from 1 to
# min_cell - 1; then only which side of 0 or 1 it lies on.
suppress_share <- function(count, n, min_cell = 11L, what = "values") {
  if (!n) return(NA)
  if (count > 0 && count < min_cell) return(paste0("above 0 (fewer than min_cell ", what, ")"))
  if (n - count > 0 && n - count < min_cell) return(paste0("below 1 (all but fewer than min_cell ", what, ")"))
  round(count / n, 3)
}

# Numbers of which some are probably times or dates: seconds or
# milliseconds since 1970 (1e8, that is 1973, up to 1e14), or dates written
# as YYYYMMDD (19000101 to 21001231). True when at least 1% of the values
# are such numbers; glucose values never are.
looks_like_epoch_times <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (!length(x)) return(FALSE)
  timeish <- (x >= 1e8 & x < 1e14) | (x >= 19000101 & x <= 21001231 & x == round(x))
  mean(timeish) >= 0.01
}

# Column names that suggest a date, a time or a clock.
looks_like_time_column <- function(name) {
  grepl(
    "(^|[^a-z])(time|times|date|dates|datetime|timestamp|timestamps|ts|dt|epoch|clock|day|days)([^a-z]|$)",
    tolower(gsub("([a-z])([A-Z])", "\\1_\\2", name))
  )
}

# A percentage is shown only when its numerator may be shown.
suppress_pct <- function(pct, numerator, min_cell = 11L, digits = 2L) {
  numerator <- suppressWarnings(as.numeric(numerator))
  pct <- suppressWarnings(as.numeric(pct))
  unname(ifelse(
    is.na(pct) | is.na(numerator), "NA",
    ifelse(numerator == 0, "0",
      ifelse(numerator < min_cell, "suppressed",
        formatC(pct, format = "f", digits = digits)
      )
    )
  ))
}

# Column names that suggest an identifier. Values of such columns are never
# shown, whatever the level below records.
looks_like_identifier_column <- function(name) {
  # A glucose column (for example "Sensor Glucose (mg/dL)") is not an
  # identifier, whatever other words its name holds.
  if (grepl("glucose", tolower(name), fixed = TRUE)) return(FALSE)
  grepl(
    "(^|[^a-z])(id|ids|key|mrn|icn|ssn|subject|patient|participant|person|pid|user|name|email|phone|address|zip|dob|birth|serial|sn|number|imei|uuid|guid|account|sensor|device|transmitter|receiver|clinician|provider|physician|doctor|nurse|staff|site|clinic|location)([^a-z]|$)",
    tolower(gsub("([a-z])([A-Z])", "\\1_\\2", name))
  )
}

# A text value that may be shown as a code (for example Low, High, EGV):
# short, no digits, not from an identifier column.
is_showable_code <- function(values) {
  values <- as.character(values)
  !is.na(values) & nchar(values) <= 24L & !grepl("[0-9]", values) &
    !grepl("@", values, fixed = TRUE)
}

# The shape of a date or time written as text: digits become 9, letters
# become A, except the markers that describe a format (T, Z, AM, PM, UTC).
# Values are never returned, only their shapes.
text_shape <- function(values) {
  values <- as.character(values)
  shape <- gsub("[0-9]", "9", values)
  protect <- c("UTC", "AM", "PM", "am", "pm", "T", "Z")
  for (i in seq_along(protect)) {
    shape <- gsub(protect[[i]], sprintf("\001%d\002", i), shape, fixed = TRUE)
  }
  shape <- gsub("[A-Za-z]", "A", shape)
  for (i in seq_along(protect)) {
    shape <- gsub(sprintf("\001%d\002", i), protect[[i]], shape, fixed = TRUE)
  }
  shape
}

# Header printed by every agent-facing script.
agent_header <- function(access, title) {
  lines <- c(
    paste0("# ", title),
    paste0("Agent access level: ", access$level,
           if (!identical(access$level, access$requested_level))
             paste0(" (file asks for ", access$requested_level, ")") else ""),
    if (nzchar(access$note %||% "")) paste0("Note: ", access$note)
  )
  if (identical(access$level, "none")) {
    lines <- c(lines, paste0(
      "Nothing derived from the data is shown at this level. Open the files ",
      "named below yourself; anything you paste into the conversation is ",
      "sent to the AI service."
    ))
  }
  lines
}

emit <- function(lines) cat(paste0(lines, collapse = "\n"), "\n", sep = "")

# Every agent script calls this before it reads anything from the project.
# Exit status 6: the agent may not work on these data.
stop_unless_ai_use_allowed <- function(access, title) {
  if (isTRUE(access$ai_use_allowed)) return(invisible(TRUE))
  state <- access$ai_use %||% "unconfirmed"
  emit(c(
    paste0("# ", title),
    paste0("Stopped: ", AGENT_ACCESS_FILE, " has ai_use: ", state, ". Nothing was read."),
    if (identical(state, "not_allowed"))
      "These data may not be used with an AI service." else
      paste0("Using an AI service with these data has not been confirmed. Only the user ",
             "sets ai_use: allowed, after the data steward (or the data use terms) ",
             "allows this AI service with these data."),
    "Without an agent, the same steps are in docs/RUN_ON_YOUR_DATA.md."
  ))
  quit(save = "no", status = 6L)
}

# The project's results folder, its latest audit run and latest cleaning run.
locate_project_runs <- function(project_dir) {
  profile_path <- file.path(project_dir, "dataset_profile.generated.yaml")
  if (!file.exists(profile_path)) {
    return(list(profile_path = NULL, results = NULL, audit = NULL, cleaning = NULL))
  }
  profile <- yaml::read_yaml(profile_path)
  output <- profile$output_directory %||% "results"
  results <- if (grepl("^(/|~|[A-Za-z]:)", output)) path.expand(output) else
    file.path(dirname(normalizePath(profile_path)), output)
  pointer <- function(name) {
    path <- file.path(results, name)
    if (!file.exists(path)) return(NULL)
    dir <- yaml::read_yaml(path)$output_directory %||% NULL
    if (is.null(dir) || !dir.exists(dir)) NULL else dir
  }
  list(
    profile_path = normalizePath(profile_path),
    profile = profile,
    results = results,
    audit = pointer("latest_run.yaml"),
    cleaning = pointer("latest_cleaning_run.yaml")
  )
}

# Fails when a path would put project files inside the repository.
assert_outside_repository <- function(path, repo_root) {
  target <- normalizePath(path, mustWork = FALSE)
  repo <- normalizePath(repo_root, mustWork = TRUE)
  if (identical(target, repo) || startsWith(paste0(target, "/"), paste0(repo, "/"))) {
    stop("The project folder must be outside the repository: ", path, call. = FALSE)
  }
  invisible(TRUE)
}

# Command-line arguments: positional arguments, options that take a value
# (--name VALUE), and flags (--name).
parse_agent_arguments <- function(arguments, value_options = character(),
                                  flag_options = character()) {
  positional <- character(); options <- list(); flags <- character()
  i <- 1L
  while (i <= length(arguments)) {
    a <- arguments[[i]]
    if (a %in% value_options) {
      if (i == length(arguments)) stop("Option ", a, " needs a value.", call. = FALSE)
      options[[sub("^--", "", a)]] <- arguments[[i + 1L]]
      i <- i + 2L
    } else if (a %in% flag_options) {
      flags <- c(flags, sub("^--", "", a)); i <- i + 1L
    } else if (startsWith(a, "--")) {
      stop("Unknown option ", a, call. = FALSE)
    } else {
      positional <- c(positional, a); i <- i + 1L
    }
  }
  list(positional = positional, options = options, flags = flags)
}

# Free text written by the pipeline (reasons, status notes) can carry counts,
# for example "3 participant(s) would lose ...". Whole numbers below min_cell
# that are not percentages, decimals or parts of identifiers are replaced by
# the band.
suppress_counts_in_text <- function(text, min_cell = 11L) {
  vapply(as.character(text), function(t) {
    if (is.na(t)) return(t)
    m <- gregexpr("(?<![0-9A-Za-z._-])[0-9]+(?![0-9.%A-Za-z_-])", t, perl = TRUE)
    hits <- regmatches(t, m)[[1]]
    if (!length(hits)) return(t)
    replacement <- ifelse(as.numeric(hits) > 0 & as.numeric(hits) < min_cell,
                          paste0("1-", min_cell - 1L), hits)
    regmatches(t, m) <- list(replacement)
    t
  }, character(1), USE.NAMES = FALSE)
}
