#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))

temporary_root <- tempfile("cgm-workflow-smoke-")
dir.create(temporary_root, recursive = TRUE)
raw_directory <- file.path(temporary_root, "raw")
cleaned_directory <- file.path(temporary_root, "cleaned")
aireadi_directory <- file.path(temporary_root, "aireadi")
dir.create(raw_directory)
dir.create(cleaned_directory)

set.seed(20260730)
patients <- paste0("P", 1:3)
timestamps <- seq(
  as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
  by = "5 min",
  length.out = 576
)
base <- expand.grid(
  patientid = patients,
  displaytime = timestamps,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
) |>
  dplyr::arrange(patientid, displaytime) |>
  dplyr::group_by(patientid) |>
  dplyr::mutate(
    glucose = 125 +
      35 * sin(dplyr::row_number() / 30) +
      as.numeric(factor(patientid)) * 3
  ) |>
  dplyr::ungroup()

# Build small Open mHealth-style JSON fixtures so this smoke test never relies
# on real AI-READI files.
aireadi_json_directory <- file.path(temporary_root, "aireadi-json")
dir.create(aireadi_json_directory)
for (patient in patients) {
  patient_rows <- base[base$patientid == patient, , drop = FALSE]
  glucose_values <- as.character(round(patient_rows$glucose))
  glucose_values[c(25, 250)] <- c("Low", "High")
  observations <- lapply(seq_len(nrow(patient_rows)), function(index) {
    start_time <- patient_rows$displaytime[[index]]
    list(
      blood_glucose = list(
        value = glucose_values[[index]],
        unit = "mg/dL"
      ),
      effective_time_frame = list(time_interval = list(
        start_date_time = format(
          start_time,
          "%Y-%m-%dT%H:%M:%SZ",
          tz = "UTC"
        ),
        end_date_time = format(
          start_time + 300,
          "%Y-%m-%dT%H:%M:%SZ",
          tz = "UTC"
        )
      )),
      event_type = "egv",
      source_device_id = "synthetic-device",
      transmitter_id = paste0("synthetic-", patient),
      transmitter_time = list(
        value = (index - 1L) * 300,
        unit = "s"
      )
    )
  })
  jsonlite::write_json(
    list(
      header = list(patient_id = patient, timezone = "UTC"),
      body = list(cgm = observations)
    ),
    file.path(aireadi_json_directory, paste0(patient, "_DEX.json")),
    auto_unbox = TRUE,
    pretty = FALSE
  )
}
cleaned <- base
raw <- dplyr::bind_rows(
  base,
  base[c(50, 700), , drop = FALSE]
)
raw$glucose[c(10, 900)] <- c(10, 500)

arrow::write_parquet(
  raw,
  file.path(raw_directory, "raw.parquet"),
  compression = "zstd"
)
arrow::write_parquet(
  cleaned,
  file.path(cleaned_directory, "cleaned.parquet"),
  compression = "zstd"
)

main_config_path <- file.path(
  analysis_root,
  "config",
  "analysis_config.yaml"
)
config <- yaml::read_yaml(main_config_path)
config$project$checklist_path <- file.path(
  analysis_root,
  "config",
  "cgm_quality_checklist.yaml"
)
config$project$data_contract_path <- file.path(
  analysis_root,
  "config",
  "data_contract.yaml"
)
config$project$profiles_path <- file.path(
  analysis_root,
  "config",
  "profiles.yaml"
)
config$project$verification_registry_path <- file.path(
  analysis_root,
  "config",
  "rule_verification.yaml"
)
config$project$rule_evidence_basis_path <- file.path(
  analysis_root,
  "config",
  "rule_evidence_basis.yaml"
)
config$project$dataset_profile_example_path <- file.path(
  analysis_root,
  "config",
  "dataset_profile.example.yaml"
)
config$project$checklist_schema_path <- file.path(
  analysis_root,
  "config",
  "schemas",
  "cgm_quality_checklist.schema.json"
)
config$project$dataset_profile_schema_path <- file.path(
  analysis_root,
  "config",
  "schemas",
  "dataset_profile.schema.json"
)
config$project$device_profiles_path <- file.path(
  analysis_root,
  "config",
  "device_profiles.yaml"
)
config$project$device_profiles_schema_path <- file.path(
  analysis_root,
  "config",
  "schemas",
  "device_profiles.schema.json"
)
config$project$clinical_metrics_path <- file.path(
  analysis_root,
  "config",
  "clinical_metrics.yaml"
)
config$project$clinical_metrics_schema_path <- file.path(
  analysis_root,
  "config",
  "schemas",
  "clinical_metrics.schema.json"
)
config$project$interoperability_crosswalk_path <- file.path(
  analysis_root,
  "config",
  "interoperability_crosswalk.yaml"
)
config$project$interoperability_crosswalk_schema_path <- file.path(
  analysis_root,
  "config",
  "schemas",
  "interoperability_crosswalk.schema.json"
)
config$datasets$comparison$raw$path <- raw_directory
config$datasets$comparison$cleaned$path <- cleaned_directory
config$datasets$comparison$issues$path <- NULL
# The synthetic raw and cleaned tables use export-style column names.
export_columns <- list(patient_id = "patientid", timestamp = "displaytime", glucose = "glucose")
config$datasets$comparison$raw$columns <- export_columns
config$datasets$comparison$cleaned$columns <- export_columns
config$datasets$aireadi$json_root <- aireadi_json_directory
config$datasets$aireadi$manifest_path <- file.path(
  aireadi_json_directory,
  "synthetic_manifest.tsv"
)
config$datasets$aireadi$parquet_path <- aireadi_directory
# The converted synthetic JSON files double as the clean benchmark reference.
config$datasets$benchmark_reference$parquet_path <- aireadi_directory
config$analysis$window$days <- 2
config$analysis$bootstrap$replicates <- 50
config$benchmark$sample_patients <- 2
config$benchmark$eligible_min_records_per_patient <- 100
config$benchmark$injections_per_type <- 10
config$outputs$patient_impact_dir <- file.path(
  temporary_root,
  "patient-impact"
)
config$outputs$injection_benchmark_dir <- file.path(
  temporary_root,
  "benchmark"
)
config$outputs$checklist_csv <- file.path(
  temporary_root,
  "checklist.csv"
)
config$outputs$configuration_validation_dir <- file.path(
  temporary_root,
  "configuration-validation"
)
config$outputs$rule_implementation_matrix_csv <- file.path(
  temporary_root,
  "rule-implementation-matrix.csv"
)
config$outputs$rule_evidence_basis_csv <- file.path(
  temporary_root,
  "rule-evidence-basis.csv"
)
temporary_config_path <- file.path(temporary_root, "config.yaml")
yaml::write_yaml(config, temporary_config_path)

configuration_validation_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(
    file.path(analysis_root, "scripts", "validate_cgm_configuration.R"),
    temporary_config_path
  )
)
stopifnot(identical(configuration_validation_status, 0L))
stopifnot(file.exists(config$outputs$rule_implementation_matrix_csv))

value005_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "value005_sensitivity_test.R")
)
stopifnot(identical(value005_test_status, 0L))

value003_numeric_codes_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "value003_numeric_codes_test.R")
)
stopifnot(identical(value003_numeric_codes_test_status, 0L))

complete003_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "complete003_selective_missingness_test.R")
)
stopifnot(identical(complete003_test_status, 0L))

unit_switch_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "unit_switch_test.R")
)
stopifnot(identical(unit_switch_test_status, 0L))

checklist <- read_quality_checklist(
  read_analysis_config(temporary_config_path)
)
validate_quality_checklist(checklist)
stopifnot(length(checklist$rules) >= 30)
contract <- read_data_contract(
  read_analysis_config(temporary_config_path)
)
validate_data_contract(contract)

patient_result <- run_patient_impact_analysis(temporary_config_path)
required_patient_outputs <- c(
  "patient_metrics_raw.parquet",
  "patient_metrics_cleaned.parquet",
  "patient_metric_changes.parquet",
  "patient_clinical_impact.parquet",
  "cohort_metric_summary.csv",
  "clinical_threshold_summary.csv",
  "cohort_flow_summary.csv",
  "run_manifest.yaml"
)
stopifnot(all(file.exists(file.path(
  patient_result,
  required_patient_outputs
))))
impact <- arrow::read_parquet(
  file.path(patient_result, "patient_clinical_impact.parquet")
)
stopifnot(nrow(impact) == length(patients))
stopifnot(any(abs(impact$delta_mean_glucose_mg_dl) > 0))
stopifnot(all(impact$pair_status == "paired"))
cohort_flow <- read.csv(file.path(patient_result, "cohort_flow_summary.csv"))
stopifnot(
  cohort_flow$participant_count[
    cohort_flow$stage == "paired_metric_computable"
  ] == length(patients)
)

convert_aireadi_json_to_parquet(
  temporary_config_path,
  batch_size = 1L,
  max_files = 3L,
  output_path = aireadi_directory
)
converted <- arrow::open_dataset(
  parquet_sources(aireadi_directory),
  format = "parquet"
)
stopifnot(all(c(
  "patient_id",
  "timestamp",
  "glucose_mg_dl",
  "glucose_original",
  "glucose_censor"
) %in% names(converted$schema)))
stopifnot(converted |> dplyr::summarise(n = dplyr::n()) |> dplyr::collect() |> dplyr::pull(n) > 0)

benchmark_result <- run_injection_benchmark_analysis(temporary_config_path)
performance <- read.csv(
  file.path(benchmark_result, "detection_performance.csv")
)
stopifnot(all(performance$recovery_recall >= 0.95))
stopifnot(file.exists(file.path(
  benchmark_result,
  "metric_restoration.csv"
)))

profile_audit_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "profile_audit_test.R")
)
stopifnot(identical(profile_audit_test_status, 0L))

partitioned_audit_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "partitioned_audit_test.R")
)
stopifnot(identical(partitioned_audit_test_status, 0L))

file_order_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "file_order_test.R")
)
stopifnot(identical(file_order_test_status, 0L))

sequence_rules_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "sequence_rules_test.R")
)
stopifnot(identical(sequence_rules_test_status, 0L))

dup004_complete003_audit_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "dup004_complete003_audit_test.R")
)
stopifnot(identical(dup004_complete003_audit_test_status, 0L))

two_clock_keys_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "two_clock_keys_test.R")
)
stopifnot(identical(two_clock_keys_test_status, 0L))

partitioned_preflight_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "partitioned_preflight_test.R")
)
stopifnot(identical(partitioned_preflight_test_status, 0L))

device_profile_resolution_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "device_profile_resolution_test.R")
)
stopifnot(identical(device_profile_resolution_test_status, 0L))

clinical_metric_registry_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "clinical_metric_registry_test.R")
)
stopifnot(identical(clinical_metric_registry_test_status, 0L))

dup004_shift_and_censoring_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "dup004_shift_and_censoring_test.R")
)
stopifnot(identical(dup004_shift_and_censoring_test_status, 0L))

hypoglycemia_event_definition_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "hypoglycemia_event_definition_test.R")
)
stopifnot(identical(hypoglycemia_event_definition_test_status, 0L))

interpolation_checks_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "interpolation_checks_test.R")
)
stopifnot(identical(interpolation_checks_test_status, 0L))

idempotence_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "idempotence_test.R")
)
stopifnot(identical(idempotence_test_status, 0L))

hypoglycemia_event_analysis_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "hypoglycemia_event_analysis_test.R")
)
stopifnot(identical(hypoglycemia_event_analysis_test_status, 0L))

evidence_registry_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "evidence_registry_test.R")
)
stopifnot(identical(evidence_registry_test_status, 0L))

complete002_coverage_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "complete002_coverage_test.R")
)
stopifnot(identical(complete002_coverage_test_status, 0L))

rule_evidence_basis_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c(
    file.path(analysis_root, "scripts", "validate_rule_evidence_basis.R"),
    file.path(temporary_root, "rule-evidence-validation")
  )
)
stopifnot(identical(rule_evidence_basis_test_status, 0L))

priority_rule_handlers_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "priority_rule_handlers_test.R")
)
stopifnot(identical(priority_rule_handlers_test_status, 0L))

partitioned_pipeline_test_status <- system2(
  file.path(R.home("bin"), "Rscript"),
  file.path(analysis_root, "tests", "partitioned_pipeline_test.R")
)
stopifnot(identical(partitioned_pipeline_test_status, 0L))

cat("CGM workflow smoke test passed:", temporary_root, "\n")
