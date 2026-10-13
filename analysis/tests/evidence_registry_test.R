#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(yaml))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))

registry <- read_yaml(file.path(analysis_root, "config", "evidence_registry.yaml"))
basis <- read_yaml(file.path(analysis_root, "config", "rule_evidence_basis.yaml"))
devices <- read_yaml(file.path(analysis_root, "config", "device_profiles.yaml"))

source_ids <- vapply(registry$sources, `[[`, character(1), "id")
stopifnot(
  length(source_ids) > 0L,
  !anyDuplicated(source_ids),
  all(vapply(registry$sources, function(s) {
    s$evidence_class %in% names(registry$registry$evidence_classes) &&
      length(s$title) == 1L && nzchar(s$title) &&
      length(s$last_verified) == 1L
  }, logical(1)))
)

# Every published source the configuration cites must resolve in the registry.
cited <- unique(c(
  unlist(lapply(basis$entries, `[[`, "external_source_ids"), use.names = FALSE),
  unlist(lapply(devices$profiles, `[[`, "source_ids"), use.names = FALSE),
  unlist(devices$device_profile_registry$standards_alignment$source_ids, use.names = FALSE)
))
unknown <- setdiff(cited, source_ids)
if (length(unknown)) {
  stop("Cited sources missing from the evidence registry: ",
       paste(unknown, collapse = ", "), call. = FALSE)
}

cat("Evidence registry integrity test passed:", length(source_ids), "sources,",
    length(cited), "cited\n")
