#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(yaml))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "privacy_release_preflight.R"))
policy_path <- file.path(analysis_root, "config", "privacy_release_policy.yaml")

temporary_root <- tempfile("cgm-privacy-release-test-")
dir.create(temporary_root, recursive = TRUE)

write_manifest <- function(root, paths, id) {
  entries <- lapply(paths, function(path) {
    absolute <- file.path(root, path)
    list(
      relative_path = path,
      size_bytes = as.numeric(file.info(absolute)$size),
      md5 = unname(tools::md5sum(absolute))
    )
  })
  manifest <- list(
    release_candidate = list(id = id, version = "test-0.1.0"),
    files = entries
  )
  path <- file.path(root, "release_candidate_manifest.yaml")
  write_yaml(manifest, path)
  path
}

write_declaration <- function(root, id, risky = FALSE, approved = TRUE) {
  status <- if (approved) "approved" else "pending"
  declaration <- list(
    release_privacy_declaration = list(
      id = paste0(id, "-privacy"),
      version = "0.1.0",
      candidate_id = id,
      candidate_version = "test-0.1.0",
      intended_release = list(
        access_model = "public",
        anticipated_recipients = "unrestricted"
      ),
      declarations = list(
        person_or_record_level_rows_included = risky,
        dates_finer_than_year_included = FALSE,
        specific_device_or_transmitter_identifiers_included = FALSE,
        direct_identifiers_included = risky,
        linkable_codes_included = FALSE,
        free_text_included = FALSE
      ),
      reviews = list(
        institutional_privacy_review = status,
        data_use_terms_review = status,
        release_owner_signoff = status
      )
    )
  )
  path <- file.path(root, "release_privacy_declaration.yaml")
  write_yaml(declaration, path)
  path
}

safe_root <- file.path(temporary_root, "safe")
dir.create(safe_root)
writeLines("# Synthetic CGM framework\nNo participant data are included.", file.path(safe_root, "README.md"))
writeLines("value <- 1L", file.path(safe_root, "analysis.R"))
safe_manifest <- write_manifest(safe_root, c("README.md", "analysis.R"), "safe-fixture")
safe_declaration <- write_declaration(safe_root, "safe-fixture")
safe_output <- file.path(safe_root, "preflight")
safe <- run_privacy_release_preflight(
  safe_manifest, safe_declaration, policy_path, safe_output
)
stopifnot(
  identical(safe$summary$preflight$status, "passed_with_scope_limits"),
  safe$summary$findings$total == 0L,
  safe$summary$candidate$enumerated_files == 2L,
  safe$summary$candidate$checksum_matches == 2L,
  file.exists(file.path(safe_output, "privacy_preflight_summary.yaml")),
  file.exists(file.path(safe_output, "privacy_findings.csv"))
)

risky_root <- file.path(temporary_root, "risky")
dir.create(risky_root)
writeLines("source_path <- '/Users/example/private-cgm'", file.path(risky_root, "analysis.R"))
writeBin(as.raw(c(1, 2, 3)), file.path(risky_root, "participant_data.parquet"))
risky_manifest <- write_manifest(
  risky_root,
  c("analysis.R", "participant_data.parquet"),
  "risky-fixture"
)
risky_declaration <- write_declaration(
  risky_root, "risky-fixture", risky = TRUE, approved = FALSE
)
risky <- run_privacy_release_preflight(
  risky_manifest, risky_declaration, policy_path
)
stopifnot(
  identical(risky$summary$preflight$status, "blocked"),
  all(c(
    "blocked_release_extension",
    "risky_content_declared",
    "required_review_not_approved",
    "machine_local_path"
  ) %in% risky$findings$finding_id),
  !any(grepl("private-cgm", risky$findings$message, fixed = TRUE))
)

writeLines("value <- 2L", file.path(safe_root, "analysis.R"))
checksum_failure <- run_privacy_release_preflight(
  safe_manifest, safe_declaration, policy_path
)
stopifnot(
  identical(checksum_failure$summary$preflight$status, "blocked"),
  "manifest_checksum_mismatch" %in% checksum_failure$findings$finding_id
)

cat("PRIVACY-001 release-preflight tests passed\n")
