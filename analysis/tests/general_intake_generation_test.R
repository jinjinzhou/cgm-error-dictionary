#!/usr/bin/env Rscript

# Integration checks for the reusable intake generator, using synthetic data.
suppressPackageStartupMessages({library(arrow); library(data.table); library(yaml)})
script_path <- sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[[1]])
if (!file.exists(script_path)) script_path <- gsub("~+~", " ", script_path, fixed=TRUE)
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "project_paths.R"))

test_root <- file.path(tempdir(), "general intake with spaces")
bundle <- file.path(test_root, "copied framework")
for (directory in c("R", "scripts", "config")) {
  dir.create(file.path(bundle, "analysis", directory), recursive=TRUE, showWarnings=FALSE)
}
for (relative in c("R/project_paths.R", "scripts/generate_profile_from_intake.R",
                   "config/device_profiles.yaml")) {
  stopifnot(file.copy(file.path(analysis_root, relative), file.path(bundle, "analysis", relative)))
}
workspace <- file.path(test_root, "study workspace")
dir.create(file.path(workspace, "data"), recursive=TRUE, showWarnings=FALSE)
dir.create(file.path(workspace, "intake forms"), showWarnings=FALSE)
input <- file.path(workspace, "data", "source.parquet")
write_parquet(data.frame(
  person_key=c("SYN_A", "SYN_A", "SYN_B"),
  reading_time=c("2026-01-01T00:00:00Z", "2026-01-01T00:05:00Z", "2026-01-01T00:00:00Z"),
  glucose=c("100", "Low", "120"), original=c("100", "Low", "120")
), input)
input_before <- tools::md5sum(input)
answers <- c(
  project_name="synthetic_intake_test", input_path="../data/source.parquet",
  patient_id_column="person_key", timestamp_column="reading_time",
  glucose_column="glucose", glucose_original_column="original", glucose_censor_column="",
  glucose_unit="mg/dL", timezone="unknown", timestamp_semantics="unknown",
  source_template="Generic / device not yet verified",
  output_directory="../results/not_created_yet", protected_output_confirmed="no"
)
intake_path <- file.path(workspace, "intake forms", "intake.csv")
write_intake <- function(values) {
  fwrite(data.table(field=names(values), question=names(values), answer=unname(values),
                   why_needed="synthetic test"), intake_path)
}
write_intake(answers)
generator <- file.path(bundle, "analysis", "scripts", "generate_profile_from_intake.R")
run_generator <- function(output_dir) {
  output <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
    shQuote(c("--vanilla", generator, intake_path, output_dir)), stdout=TRUE, stderr=TRUE))
  status <- attr(output, "status")
  list(status=if (is.null(status)) 0L else status, output=output)
}

# A new relative output directory must not turn relative intake answers into
# machine-specific absolute profile paths. The script and input paths contain spaces.
old_directory <- setwd(workspace)
result <- run_generator("generated profiles/deeper")
setwd(old_directory)
if (result$status != 0L) stop(paste(result$output, collapse="\n"))
profile_dir <- file.path(workspace, "generated profiles", "deeper")
profile <- read_yaml(file.path(profile_dir, "dataset_profile.generated.yaml"))
review <- read_yaml(file.path(profile_dir, "intake_review.generated.yaml"))
stopifnot(
  !is_absolute_path(profile$input$path), !is_absolute_path(profile$output_directory),
  normalizePath(resolve_recorded_path(profile$input$path, profile_dir)) == normalizePath(input),
  identical(profile$mode, "audit_only"),
  identical(profile$profile, "conservative_cgm_v1"),
  identical(profile$device$profile_id, "unverified"),
  identical(profile$time$timezone, "unknown"),
  identical(profile$time$timestamp_semantics, "unknown"),
  identical(profile$execution$protected_output_confirmed, FALSE),
  review$automatically_observed$parquet_rows == 3,
  identical(review$source_values_read, FALSE),
  identical(review$participant_identifiers_read, FALSE),
  grepl("audit_decide_clean.R", review$next_step, fixed=TRUE),
  identical(input_before, tools::md5sum(input)),
  !dir.exists(file.path(workspace, "results"))
)
cat("Relative output, spaced paths, preserved unknowns, and immutable input: passed\n")

# An explicit absolute input path remains explicit.
absolute_answers <- answers
absolute_answers[["input_path"]] <- normalizePath(input)
write_intake(absolute_answers)
absolute_result <- run_generator(file.path(workspace, "absolute_profile"))
stopifnot(absolute_result$status == 0L)
absolute_profile <- read_yaml(file.path(workspace, "absolute_profile", "dataset_profile.generated.yaml"))
stopifnot(absolute_profile$input$path == normalizePath(input))

# Misspelled mappings and unknown device IDs must not produce a usable profile.
bad_answers <- answers
bad_answers[["glucose_original_column"]] <- "absent_optional_column"
write_intake(bad_answers)
bad_dir <- file.path(workspace, "bad_mapping")
bad_result <- run_generator(bad_dir)
stopifnot(bad_result$status != 0L,
          file.exists(file.path(bad_dir, "intake_mapping_errors.generated.csv")),
          !file.exists(file.path(bad_dir, "dataset_profile.generated.yaml")))
bad_answers <- answers
bad_answers[["source_template"]] <- "invented_device"
write_intake(bad_answers)
bad_device_dir <- file.path(workspace, "bad_device")
stopifnot(run_generator(bad_device_dir)$status != 0L,
          !file.exists(file.path(bad_device_dir, "dataset_profile.generated.yaml")))
write_intake(answers)
cat("Explicit absolute paths and invalid-input refusal: passed\n")

# The relative profile should resolve the same source after moving the study.
moved_workspace <- paste0(workspace, " relocated")
stopifnot(file.rename(workspace, moved_workspace))
moved_profile_dir <- file.path(moved_workspace, "generated profiles", "deeper")
moved_input <- resolve_recorded_path(profile$input$path, moved_profile_dir)
stopifnot(file.exists(moved_input),
          unname(tools::md5sum(moved_input)) == unname(input_before),
          identical(path_components(resolve_recorded_path(profile$output_directory, moved_profile_dir)),
                    path_components(file.path(moved_workspace, "results", "not_created_yet"))))
cat("Relocated study profile: passed\n")
cat("General intake generation integration tests passed.\n")
