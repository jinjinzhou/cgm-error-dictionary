#!/usr/bin/env Rscript

# Beginner-facing launcher. The dataset profile selects the execution engine;
# the specialized runners retain their own validation and safety checks.

suppressPackageStartupMessages(library(yaml))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))

arguments <- commandArgs(trailingOnly = TRUE)
if (!length(arguments)) {
  stop(
    "Usage: Rscript audit_cgm.R DATASET_PROFILE.yaml [ANALYSIS_CONFIG.yaml]",
    call. = FALSE
  )
}

profile_path <- normalizePath(arguments[[1]], mustWork = TRUE)
profile <- yaml::read_yaml(profile_path)
engine_value <- profile$execution$engine
if (is.null(engine_value)) engine_value <- "partitioned_hash"
engine <- tolower(as.character(engine_value))

runner <- switch(
  engine,
  in_memory = "run_cgm_quality_audit.R",
  partitioned_hash = "run_cgm_quality_audit_partitioned.R",
  stop(
    "execution.engine must be in_memory or partitioned_hash.",
    call. = FALSE
  )
)

message("Selected CGM audit engine: ", engine)
if (identical(engine, "partitioned_hash")) {
  message("Running footer-only safety preflight...")
  preflight_status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      file.path(analysis_root, "scripts", "preflight_cgm_quality_audit.R"),
      arguments
    )
  )
  if (!identical(preflight_status, 0L)) {
    quit(save = "no", status = preflight_status)
  }
  # Same absolute-path semantics as is_absolute_path() in R/cgm_workflow.R;
  # the drive-letter alternative keeps Windows absolute paths absolute.
  output_root <- if (grepl("^/", profile$output_directory) ||
                     grepl("^[A-Za-z]:[/\\\\]", profile$output_directory)) {
    profile$output_directory
  } else {
    file.path(dirname(profile_path), profile$output_directory)
  }
  preflight_pointer_path <- file.path(output_root, "latest_preflight.yaml")
  if (!file.exists(preflight_pointer_path)) {
    stop("The preflight finished without a readable status pointer.", call. = FALSE)
  }
  preflight_pointer <- yaml::read_yaml(preflight_pointer_path)
  message("Preflight status: ", preflight_pointer$status)
  if (!identical(preflight_pointer$status, "ready")) {
    message("Review: ", file.path(
      preflight_pointer$output_directory,
      "preflight_report.md"
    ))
    stop(
      "The full audit was not started because the preflight is not ready.",
      call. = FALSE
    )
  }
}
status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(file.path(analysis_root, "scripts", runner), arguments)
)
if (!identical(status, 0L)) {
  quit(save = "no", status = status)
}
