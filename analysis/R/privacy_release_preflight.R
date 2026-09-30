suppressPackageStartupMessages(library(yaml))

privacy_scalar <- function(value, label) {
  if (length(value) != 1L || is.na(value) || !nzchar(trimws(as.character(value)))) {
    stop(label, " must contain one nonempty scalar.", call. = FALSE)
  }
  as.character(value)
}

privacy_relative_path <- function(value) {
  value <- gsub("\\\\", "/", privacy_scalar(value, "release file path"))
  if (startsWith(value, "/") || grepl("(^|/)\\.\\.(/|$)", value)) {
    stop("Release manifest paths must be relative and may not traverse upward: ", value, call. = FALSE)
  }
  sub("^\\./", "", value)
}

privacy_manifest_files <- function(manifest) {
  entries <- manifest$files
  if (is.null(entries) || !length(entries)) {
    stop("Release manifest must enumerate at least one included file.", call. = FALSE)
  }
  rows <- lapply(entries, function(entry) {
    path <- entry$relative_path %||% entry$path
    data.frame(
      relative_path = privacy_relative_path(path),
      manifest_md5 = as.character(entry$md5 %||% ""),
      stringsAsFactors = FALSE
    )
  })
  output <- do.call(rbind, rows)
  if (anyDuplicated(output$relative_path)) {
    stop("Release manifest contains duplicate file paths.", call. = FALSE)
  }
  output
}

`%||%` <- function(left, right) if (is.null(left)) right else left

privacy_finding <- function(id, category, severity, path = "", line = NA_integer_, message) {
  data.frame(
    finding_id = id,
    category = category,
    severity = severity,
    relative_path = path,
    line_number = as.integer(line),
    message = message,
    stringsAsFactors = FALSE
  )
}

privacy_empty_findings <- function() {
  privacy_finding(
    character(), character(), character(), character(), integer(), character()
  )
}

run_privacy_release_preflight <- function(
    release_manifest_path,
    declaration_path,
    policy_path,
    output_directory = NULL) {
  release_manifest_path <- normalizePath(release_manifest_path, mustWork = TRUE)
  declaration_path <- normalizePath(declaration_path, mustWork = TRUE)
  policy_path <- normalizePath(policy_path, mustWork = TRUE)
  candidate_root <- dirname(release_manifest_path)

  manifest <- read_yaml(release_manifest_path)
  declaration_document <- read_yaml(declaration_path)
  policy_document <- read_yaml(policy_path)
  declaration <- declaration_document$release_privacy_declaration
  policy <- policy_document$privacy_release_policy
  if (is.null(declaration) || is.null(policy)) {
    stop("Privacy declaration or policy root is missing.", call. = FALSE)
  }
  if (!identical(policy$checklist_rule_id, "PRIVACY-001")) {
    stop("Privacy policy must govern PRIVACY-001.", call. = FALSE)
  }

  files <- privacy_manifest_files(manifest)
  files$absolute_path <- file.path(candidate_root, files$relative_path)
  files$exists <- file.exists(files$absolute_path)
  files$extension <- sub("^.*[.]", "", basename(files$relative_path))
  files$extension[!grepl(".", basename(files$relative_path), fixed = TRUE)] <- ""
  files$observed_md5 <- ""
  files$observed_md5[files$exists] <- unname(tools::md5sum(
    files$absolute_path[files$exists]
  ))
  files$checksum_matches <- files$exists & nzchar(files$manifest_md5) &
    files$manifest_md5 == files$observed_md5
  files$text_scanned <- FALSE

  findings <- list()
  add_finding <- function(value) findings[[length(findings) + 1L]] <<- value
  allowed_matches <- list()
  add_allowed_match <- function(value) {
    allowed_matches[[length(allowed_matches) + 1L]] <<- value
  }

  pattern_ids <- vapply(policy$content_patterns, `[[`, character(1), "id")
  allowlist_entries <- declaration$content_scan_allowlist %||% list()
  allowlist_rows <- lapply(allowlist_entries, function(entry) {
    data.frame(
      pattern_id = privacy_scalar(entry$pattern_id, "allowlist pattern_id"),
      relative_path = privacy_relative_path(entry$relative_path),
      rationale = privacy_scalar(entry$rationale, "allowlist rationale"),
      stringsAsFactors = FALSE
    )
  })
  allowlist <- if (length(allowlist_rows)) {
    do.call(rbind, allowlist_rows)
  } else {
    data.frame(
      pattern_id = character(),
      relative_path = character(),
      rationale = character(),
      stringsAsFactors = FALSE
    )
  }
  allowlist$key <- paste(allowlist$pattern_id, allowlist$relative_path, sep = "||")
  if (anyDuplicated(allowlist$key)) {
    add_finding(privacy_finding(
      "duplicate_content_allowlist_entry", "allowlist", "critical",
      message = "Content-scan allowlist contains a duplicate pattern/path pair."
    ))
  }
  invalid_allowlist <- !allowlist$pattern_id %in% pattern_ids |
    !allowlist$relative_path %in% files$relative_path
  if (any(invalid_allowlist)) {
    for (index in which(invalid_allowlist)) {
      add_finding(privacy_finding(
        "invalid_content_allowlist_entry", "allowlist", "critical",
        allowlist$relative_path[[index]],
        message = "Allowlist entry does not resolve to a governed pattern and enumerated release file."
      ))
    }
  }

  candidate <- manifest$release_candidate %||% list()
  declared_candidate_id <- as.character(declaration$candidate_id %||% "")
  declared_candidate_version <- as.character(
    declaration$candidate_version %||% ""
  )
  if (
    !nzchar(declared_candidate_id) ||
      !identical(as.character(candidate$id %||% ""), declared_candidate_id) ||
      !nzchar(declared_candidate_version) ||
      !identical(
        as.character(candidate$version %||% ""),
        declared_candidate_version
      )
  ) {
    add_finding(privacy_finding(
      "candidate_identity_mismatch", "manifest_integrity", "critical",
      message = "Privacy declaration candidate identity or version does not match the release manifest."
    ))
  }

  for (index in seq_len(nrow(files))) {
    row <- files[index, , drop = FALSE]
    if (!row$exists) {
      add_finding(privacy_finding(
        "manifest_file_missing", "manifest_integrity", "critical",
        row$relative_path, message = "File enumerated in the release manifest is missing."
      ))
      next
    }
    if (!nzchar(row$manifest_md5) || !row$checksum_matches) {
      add_finding(privacy_finding(
        "manifest_checksum_mismatch", "manifest_integrity", "critical",
        row$relative_path, message = "Observed file checksum does not match the release manifest."
      ))
    }
    if (tolower(row$extension) %in% tolower(unlist(policy$blocked_extensions))) {
      add_finding(privacy_finding(
        "blocked_release_extension", "file_type", "critical",
        row$relative_path,
        message = "A patient- or record-capable file type is blocked from the public candidate by default."
      ))
    }
  }

  required_false <- unlist(policy$required_false_declarations, use.names = FALSE)
  for (field in required_false) {
    value <- declaration$declarations[[field]]
    if (is.null(value) || length(value) != 1L || is.na(value)) {
      add_finding(privacy_finding(
        "required_declaration_missing", "declaration", "critical",
        message = paste("Required declaration is missing:", field)
      ))
    } else if (!identical(value, FALSE)) {
      add_finding(privacy_finding(
        "risky_content_declared", "declaration", "critical",
        message = paste("Release declaration is not false for:", field)
      ))
    }
  }

  required_reviews <- unlist(policy$required_approved_reviews, use.names = FALSE)
  for (field in required_reviews) {
    value <- declaration$reviews[[field]]
    if (is.null(value) || !identical(tolower(as.character(value)), "approved")) {
      add_finding(privacy_finding(
        "required_review_not_approved", "approval", "critical",
        message = paste("Required review is not approved:", field)
      ))
    }
  }

  text_extensions <- tolower(unlist(policy$text_extensions, use.names = FALSE))
  patterns <- policy$content_patterns
  for (index in which(files$exists & tolower(files$extension) %in% text_extensions)) {
    path <- files$absolute_path[[index]]
    lines <- tryCatch(
      readLines(path, warn = FALSE, encoding = "UTF-8"),
      error = function(error) NULL
    )
    if (is.null(lines)) {
      add_finding(privacy_finding(
        "text_scan_failed", "content_scan", "critical",
        files$relative_path[[index]],
        message = "An enumerated text file could not be scanned."
      ))
      next
    }
    files$text_scanned[[index]] <- TRUE
    for (pattern in patterns) {
      matched <- grepl(
        pattern$regex,
        lines,
        perl = TRUE,
        ignore.case = isTRUE(pattern$ignore_case)
      )
      if (any(matched)) {
        for (line_number in which(matched)) {
          match_key <- paste(
            pattern$id, files$relative_path[[index]], sep = "||"
          )
          if (match_key %in% allowlist$key) {
            rationale <- allowlist$rationale[match(match_key, allowlist$key)]
            add_allowed_match(data.frame(
              pattern_id = pattern$id,
              relative_path = files$relative_path[[index]],
              line_number = as.integer(line_number),
              rationale = rationale,
              stringsAsFactors = FALSE
            ))
          } else {
            add_finding(privacy_finding(
              pattern$id,
              "content_scan",
              pattern$severity,
              files$relative_path[[index]],
              line_number,
              pattern$message
            ))
          }
        }
      }
    }
  }

  findings <- if (length(findings)) {
    do.call(rbind, findings)
  } else {
    privacy_empty_findings()
  }
  allowed_matches <- if (length(allowed_matches)) {
    do.call(rbind, allowed_matches)
  } else {
    data.frame(
      pattern_id = character(),
      relative_path = character(),
      line_number = integer(),
      rationale = character(),
      stringsAsFactors = FALSE
    )
  }
  status <- if (nrow(findings)) "blocked" else "passed_with_scope_limits"
  result <- list(
    preflight = list(
      id = "cgm-privacy-release-preflight",
      version = "0.1.0",
      status = status,
      created_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      checklist_rule_id = "PRIVACY-001"
    ),
    candidate = list(
      id = candidate$id %||% declaration$candidate_id,
      version = candidate$version %||% declaration$candidate_version,
      enumerated_files = nrow(files),
      existing_files = sum(files$exists),
      checksum_matches = sum(files$checksum_matches),
      text_files_scanned = sum(files$text_scanned)
    ),
    findings = list(
      total = nrow(findings),
      allowlisted_content_matches = nrow(allowed_matches),
      by_category = as.list(table(findings$category)),
      by_severity = as.list(table(findings$severity))
    ),
    checks = list(
      manifest_paths_bounded = TRUE,
      manifest_files_exist = all(files$exists),
      manifest_checksums_match = all(files$checksum_matches),
      blocked_extensions_absent = !any(findings$finding_id == "blocked_release_extension"),
      required_false_declarations_complete = !any(findings$finding_id %in% c(
        "required_declaration_missing", "risky_content_declared"
      )),
      required_reviews_approved = !any(findings$finding_id == "required_review_not_approved"),
      bounded_text_patterns_absent = !any(findings$category == "content_scan")
    ),
    policy = list(
      id = policy$id,
      version = policy$version,
      md5 = unname(tools::md5sum(policy_path))
    ),
    claim_boundary = policy$claim_boundary
  )

  if (!is.null(output_directory)) {
    dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
    inventory <- files[, c(
      "relative_path", "extension", "exists", "manifest_md5",
      "observed_md5", "checksum_matches", "text_scanned"
    )]
    utils::write.csv(
      inventory,
      file.path(output_directory, "release_file_inventory.csv"),
      row.names = FALSE,
      na = ""
    )
    utils::write.csv(
      findings,
      file.path(output_directory, "privacy_findings.csv"),
      row.names = FALSE,
      na = ""
    )
    utils::write.csv(
      allowed_matches,
      file.path(output_directory, "privacy_scan_allowlist_matches.csv"),
      row.names = FALSE,
      na = ""
    )
    write_yaml(
      result,
      file.path(output_directory, "privacy_preflight_summary.yaml")
    )
  }
  list(
    summary = result,
    findings = findings,
    inventory = files,
    allowed_matches = allowed_matches
  )
}
