#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(yaml))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
project_root <- dirname(analysis_root)

checklist_path <- file.path(analysis_root, "config", "cgm_quality_checklist.yaml")
verification_path <- file.path(analysis_root, "config", "rule_verification.yaml")
basis_path <- file.path(analysis_root, "config", "rule_evidence_basis.yaml")
registry_path <- file.path(analysis_root, "config", "evidence_registry.yaml")
arguments <- commandArgs(trailingOnly = TRUE)
output_directory <- if (length(arguments)) {
  arguments[[1]]
} else {
  file.path(analysis_root, "results")
}
output_path <- file.path(output_directory, "rule_evidence_basis.csv")
summary_path <- file.path(output_directory, "rule_evidence_basis_validation.yaml")

checklist <- read_yaml(checklist_path)
verification <- read_yaml(verification_path)
basis <- read_yaml(basis_path)
registry <- read_yaml(registry_path)

scalar_text <- function(value, label) {
  if (length(value) != 1L || is.na(value) || !nzchar(trimws(as.character(value)))) {
    stop(label, " must contain one nonempty value.", call. = FALSE)
  }
  as.character(value)
}

rule_ids <- vapply(checklist$rules, `[[`, character(1), "id")
entry_ids <- vapply(basis$entries, `[[`, character(1), "rule_id")
source_ids <- vapply(registry$sources, `[[`, character(1), "id")
source_by_id <- stats::setNames(registry$sources, source_ids)

if (anyDuplicated(entry_ids)) {
  stop("Rule evidence entries must have unique rule IDs.", call. = FALSE)
}
if (!setequal(rule_ids, entry_ids) || length(rule_ids) != length(entry_ids)) {
  stop(
    "Rule evidence entries must cover every checklist rule exactly once.",
    call. = FALSE
  )
}
if (!identical(
  as.character(basis$rule_evidence_basis$checklist_id),
  as.character(checklist$checklist$id)
)) {
  stop("Rule evidence basis references a different checklist ID.", call. = FALSE)
}
if (!identical(
  as.character(basis$rule_evidence_basis$checklist_version),
  as.character(checklist$checklist$version)
)) {
  stop("Rule evidence basis checklist version does not match.", call. = FALSE)
}
if (!identical(
  as.character(basis$rule_evidence_basis$evidence_registry_version),
  as.character(registry$registry$version)
)) {
  stop("Rule evidence basis registry version does not match.", call. = FALSE)
}

allowed_basis_levels <- names(
  basis$rule_evidence_basis$evidence_basis_levels
)
allowed_parameter_statuses <- names(
  basis$rule_evidence_basis$parameter_statuses
)

validate_source_class <- function(ids, expected_project, rule_id, field) {
  ids <- unlist(ids, use.names = FALSE)
  unknown <- setdiff(ids, source_ids)
  if (length(unknown)) {
    stop(
      rule_id, " ", field, " references unknown sources: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  if (!length(ids)) return(invisible(TRUE))
  observed_project <- vapply(ids, function(id) {
    identical(source_by_id[[id]]$evidence_class, "project")
  }, logical(1))
  if (any(observed_project != expected_project)) {
    stop(rule_id, " has a source in the wrong evidence-class field.", call. = FALSE)
  }
  invisible(TRUE)
}

for (entry in basis$entries) {
  rule_id <- entry$rule_id
  level <- scalar_text(entry$evidence_basis, paste(rule_id, "evidence_basis"))
  parameter_status <- scalar_text(
    entry$parameter_status,
    paste(rule_id, "parameter_status")
  )
  if (!level %in% allowed_basis_levels) {
    stop(rule_id, " uses an undeclared evidence-basis level.", call. = FALSE)
  }
  if (!parameter_status %in% allowed_parameter_statuses) {
    stop(rule_id, " uses an undeclared parameter status.", call. = FALSE)
  }
  scalar_text(entry$rationale, paste(rule_id, "rationale"))
  scalar_text(entry$claim_boundary, paste(rule_id, "claim_boundary"))
  validate_source_class(
    entry$external_source_ids,
    expected_project = FALSE,
    rule_id,
    "external_source_ids"
  )
}

rule_by_id <- stats::setNames(checklist$rules, rule_ids)
verification_ids <- vapply(
  verification$entries,
  `[[`,
  character(1),
  "rule_id"
)
verification_by_id <- stats::setNames(
  verification$entries,
  verification_ids
)
default_verification <- verification$verification_registry$default_for_unlisted_rule

rows <- lapply(basis$entries, function(entry) {
  rule <- rule_by_id[[entry$rule_id]]
  verification_entry <- verification_by_id[[entry$rule_id]]
  verification_status <- if (is.null(verification_entry)) {
    default_verification
  } else {
    verification_entry$verification_status
  }
  repository_boundary <- if (is.null(verification_entry)) {
    "No repository verification evidence registered."
  } else {
    verification_entry$claim_boundary
  }
  data.frame(
    rule_id = rule$id,
    label = rule$label,
    category = rule$category,
    severity = rule$severity,
    certainty = rule$certainty,
    catalog_implementation_status = as.character(rule$implementation_status),
    repository_verification_status = verification_status,
    evidence_basis = entry$evidence_basis,
    parameter_status = entry$parameter_status,
    external_source_ids = paste(
      unlist(entry$external_source_ids, use.names = FALSE),
      collapse = ";"
    ),
    rationale = entry$rationale,
    scientific_claim_boundary = entry$claim_boundary,
    repository_claim_boundary = repository_boundary,
    stringsAsFactors = FALSE
  )
})
output <- do.call(rbind, rows)
output <- output[match(rule_ids, output$rule_id), , drop = FALSE]
dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
utils::write.csv(output, output_path, row.names = FALSE, na = "")

count_values <- function(values) {
  counts <- table(values)
  stats::setNames(as.list(as.integer(counts)), names(counts))
}
summary <- list(
  validation_status = "passed",
  validated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  checklist_version = checklist$checklist$version,
  evidence_registry_version = registry$registry$version,
  rule_evidence_basis_version = basis$rule_evidence_basis$version,
  counts = list(
    checklist_rules = length(rule_ids),
    evidence_entries = length(entry_ids),
    evidence_basis = count_values(output$evidence_basis),
    parameter_status = count_values(output$parameter_status)
  ),
  invariants = list(
    one_entry_per_rule = TRUE,
    checklist_version_matches = TRUE,
    evidence_registry_version_matches = TRUE,
    all_source_ids_resolve = TRUE,
    rationales_and_claim_boundaries_are_nonempty = TRUE,
    repository_verification_is_a_separate_axis = TRUE
  ),
  outputs = list(rule_evidence_basis_csv = output_path),
  source_checksums = list(
    checklist_md5 = unname(tools::md5sum(checklist_path)),
    verification_registry_md5 = unname(tools::md5sum(verification_path)),
    evidence_registry_md5 = unname(tools::md5sum(registry_path)),
    rule_evidence_basis_md5 = unname(tools::md5sum(basis_path))
  ),
  claim_boundary = paste(
    "This validates crosswalk completeness and referential integrity.",
    "It does not establish detector accuracy, clinical validity, or",
    "transportability of project-specific thresholds."
  )
)
write_yaml(summary, summary_path)

cat("Rule evidence-basis validation passed\n")
cat("Rules:", length(rule_ids), "\n")
cat("Output:", output_path, "\n")
cat("Summary:", summary_path, "\n")
