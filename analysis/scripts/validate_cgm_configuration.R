#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))
source(file.path(analysis_root, "R", "cgm_quality_handlers.R"))
source(file.path(analysis_root, "R", "cgm_patient_sensitivity.R"))
source(file.path(analysis_root, "R", "cgm_selective_missingness.R"))
source(file.path(analysis_root, "R", "cgm_time_semantics.R"))
source(file.path(analysis_root, "R", "cgm_device_profiles.R"))

arguments <- commandArgs(trailingOnly = TRUE)
config_path <- if (length(arguments)) {
  normalizePath(arguments[[1]], mustWork = TRUE)
} else {
  file.path(analysis_root, "config", "analysis_config.yaml")
}

config <- read_analysis_config(config_path)
checklist <- read_quality_checklist(config)
contract <- read_data_contract(config)
profiles_path <- resolve_config_path(
  config$project$profiles_path,
  config$.config_path,
  must_work = TRUE
)
verification_path <- resolve_config_path(
  config$project$verification_registry_path,
  config$.config_path,
  must_work = TRUE
)
rule_evidence_basis_path <- resolve_config_path(
  config$project$rule_evidence_basis_path,
  config$.config_path,
  must_work = TRUE
)
dataset_profile_path <- resolve_config_path(
  config$project$dataset_profile_example_path,
  config$.config_path,
  must_work = TRUE
)
checklist_schema_path <- resolve_config_path(
  config$project$checklist_schema_path,
  config$.config_path,
  must_work = TRUE
)
dataset_profile_schema_path <- resolve_config_path(
  config$project$dataset_profile_schema_path,
  config$.config_path,
  must_work = TRUE
)
device_profiles_schema_path <- resolve_config_path(
  config$project$device_profiles_schema_path,
  config$.config_path,
  must_work = TRUE
)
clinical_metrics_schema_path <- resolve_config_path(
  config$project$clinical_metrics_schema_path,
  config$.config_path,
  must_work = TRUE
)
interoperability_crosswalk_path <- resolve_config_path(
  config$project$interoperability_crosswalk_path,
  config$.config_path,
  must_work = TRUE
)
interoperability_crosswalk_schema_path <- resolve_config_path(
  config$project$interoperability_crosswalk_schema_path,
  config$.config_path,
  must_work = TRUE
)
profiles <- yaml::read_yaml(profiles_path)
verification <- yaml::read_yaml(verification_path)
rule_evidence_basis <- yaml::read_yaml(rule_evidence_basis_path)
dataset_profile <- yaml::read_yaml(dataset_profile_path)
device_registry <- read_device_profile_registry(config)
clinical_metric_registry_object <- clinical_metric_registry(config)
interoperability_crosswalk <- yaml::read_yaml(interoperability_crosswalk_path)

read_declared_schema <- function(path, expected_id) {
  schema <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  if (!identical(
    as.character(schema[["$schema"]]),
    "https://json-schema.org/draft/2020-12/schema"
  )) {
    stop(path, " does not declare JSON Schema Draft 2020-12.", call. = FALSE)
  }
  if (!identical(as.character(schema[["$id"]]), expected_id)) {
    stop(path, " has an unexpected schema identifier.", call. = FALSE)
  }
  if (!identical(as.character(schema$type), "object")) {
    stop(path, " must describe a top-level object.", call. = FALSE)
  }
  schema
}
checklist_schema <- read_declared_schema(
  checklist_schema_path,
  "urn:cgm-quality:schema:rule-catalog:0.2.0"
)
dataset_profile_schema <- read_declared_schema(
  dataset_profile_schema_path,
  "urn:cgm-quality:schema:dataset-profile:0.2.0"
)
device_profiles_schema <- read_declared_schema(
  device_profiles_schema_path,
  "urn:cgm-quality:schema:device-profile-registry:0.1.0"
)
clinical_metrics_schema <- read_declared_schema(
  clinical_metrics_schema_path,
  "urn:cgm-quality:schema:clinical-metric-registry:0.2.0"
)
interoperability_crosswalk_schema <- read_declared_schema(
  interoperability_crosswalk_schema_path,
  "urn:cgm-quality:schema:interoperability-crosswalk:0.1.0"
)

schema_hint_matches <- function(yaml_path, schema_filename) {
  lines <- readLines(yaml_path, n = 5L, warn = FALSE)
  expected <- paste0("# yaml-language-server: $schema=schemas/", schema_filename)
  expected %in% lines
}
if (!schema_hint_matches(
  dataset_profile_path,
  basename(dataset_profile_schema_path)
)) {
  stop("Dataset profile YAML does not point editors to its declared schema.", call. = FALSE)
}
if (!schema_hint_matches(
  clinical_metric_registry_object$.registry_path,
  basename(clinical_metrics_schema_path)
)) {
  stop(
    "Clinical-metric YAML does not point editors to its declared schema.",
    call. = FALSE
  )
}
if (!schema_hint_matches(
  interoperability_crosswalk_path,
  basename(interoperability_crosswalk_schema_path)
)) {
  stop(
    "Interoperability-crosswalk YAML does not point editors to its declared schema.",
    call. = FALSE
  )
}

validate_quality_checklist(checklist)
validate_data_contract(contract)
validate_device_profile_registry(device_registry, checklist)
validate_clinical_metric_registry(clinical_metric_registry_object)
validate_clinical_metric_alignment(
  clinical_metric_registry_object,
  config,
  contract
)
validate_patient_pairing_contract(config, contract)

crosswalk_header <- interoperability_crosswalk$interoperability_crosswalk
if (!identical(crosswalk_header$conformance_claim, FALSE)) {
  stop("The interoperability crosswalk must not claim FHIR conformance.", call. = FALSE)
}
if (!identical(crosswalk_header$source_standard$package, "hl7.fhir.uv.cgm") ||
    !identical(crosswalk_header$source_standard$version, "1.0.0") ||
    !identical(crosswalk_header$source_standard$fhir_version, "4.0.1") ||
    !identical(crosswalk_header$source_standard$publication_status, "trial_use")) {
  stop("The interoperability crosswalk target standard is not the governed HL7 FHIR CGM 1.0.0 package.", call. = FALSE)
}
if (!identical(
  crosswalk_header$local_contract$id,
  contract$contract$id
) || !identical(
  crosswalk_header$local_contract$version,
  contract$contract$version
)) {
  stop("The interoperability crosswalk does not match the local data contract.", call. = FALSE)
}
if (!identical(
  crosswalk_header$local_metric_registry$id,
  clinical_metric_registry_object$clinical_metric_registry$id
) || !identical(
  crosswalk_header$local_metric_registry$version,
  clinical_metric_registry_object$clinical_metric_registry$version
)) {
  stop("The interoperability crosswalk does not match the clinical-metric registry.", call. = FALSE)
}
if (!identical(interoperability_crosswalk$raw_sensor_reading$loinc_code, "99504-3") ||
    !identical(interoperability_crosswalk$raw_sensor_reading$ucum_unit, "mg/dL")) {
  stop("The governed mass-unit CGM reading LOINC or UCUM mapping changed.", call. = FALSE)
}

registered_metric_ids <- names(clinical_metric_registry_object$metrics)
individual_metric_ids <- vapply(
  interoperability_crosswalk$summary$individual_metric_mappings,
  `[[`,
  character(1),
  "local_metric_id"
)
range_components <- interoperability_crosswalk$summary$times_in_ranges$components
range_names <- vapply(range_components, `[[`, character(1), "component")
range_codes <- vapply(range_components, `[[`, character(1), "loinc_code")
range_expressions <- stats::setNames(vapply(
  range_components,
  `[[`,
  character(1),
  "local_expression"
), range_names)
required_range_metric_ids <- unique(unlist(lapply(
  range_components,
  `[[`,
  "required_metric_ids"
), use.names = FALSE))
if (length(setdiff(
  c(individual_metric_ids, required_range_metric_ids),
  registered_metric_ids
))) {
  stop("The interoperability crosswalk references an unknown clinical metric.", call. = FALSE)
}
expected_range_names <- c("very_low", "low", "target", "high", "very_high")
expected_range_codes <- c(
  very_low = "104642-4",
  low = "104641-6",
  target = "97510-2",
  high = "104640-8",
  very_high = "104639-0"
)
expected_range_expressions <- c(
  very_low = "tbr_54_pct",
  low = "tbr_70_pct_minus_tbr_54_pct",
  target = "tir_70_180_pct",
  high = "tar_180_pct_minus_tar_250_pct",
  very_high = "tar_250_pct"
)
if (!setequal(range_names, expected_range_names) ||
    anyDuplicated(range_names) || anyDuplicated(range_codes) ||
    !identical(range_codes[match(names(expected_range_codes), range_names)],
               unname(expected_range_codes)) ||
    !identical(range_expressions[names(expected_range_expressions)],
               expected_range_expressions)) {
  stop("The governed five-component FHIR CGM range mapping is inconsistent.", call. = FALSE)
}
unmapped_summary_reasons <- sort(vapply(
  interoperability_crosswalk$summary$currently_unmapped_required_summary_members,
  `[[`,
  character(1),
  "reason"
))
expected_unmapped_summary_reasons <- sort(c(
  "active_days_is_not_days_of_sensor_wear",
  "record_coverage_pct_is_not_sensor_active_percentage"
))
if (!identical(unmapped_summary_reasons, expected_unmapped_summary_reasons) ||
    !identical(
      interoperability_crosswalk$summary$full_summary_export_readiness,
      "blocked_missing_true_days_of_wear_and_sensor_active_percentage"
    )) {
  stop("The FHIR CGM summary must remain blocked while wear and active-time semantics are unavailable.", call. = FALSE)
}
bootstrap_replicates <- suppressWarnings(as.integer(
  config$analysis$bootstrap$replicates
))
bootstrap_confidence <- suppressWarnings(as.numeric(
  config$analysis$bootstrap$confidence_level
))
if (length(bootstrap_replicates) != 1L || is.na(bootstrap_replicates) ||
    bootstrap_replicates < 1L) {
  stop("Bootstrap replicates must be a positive integer.", call. = FALSE)
}
if (length(bootstrap_confidence) != 1L ||
    !is.finite(bootstrap_confidence) ||
    bootstrap_confidence <= 0 || bootstrap_confidence >= 1) {
  stop("Bootstrap confidence level must be between 0 and 1.", call. = FALSE)
}
if (!identical(
  config$analysis$episodes$sensitivity_count_policy,
  "exclude_any_boundary_censored"
)) {
  stop(
    "The governed event sensitivity count policy must exclude any boundary-censored event.",
    call. = FALSE
  )
}

binning_contract <- config$analysis$binning
validate_binning_contract(binning_contract)
time_semantics_config <- validate_time_semantics_parameters(
  config$analysis$time_semantics
)

rule_by_id <- stats::setNames(checklist$rules, vapply(
  checklist$rules,
  `[[`,
  character(1),
  "id"
))
time002_parameters <- rule_by_id[["TIME-002"]]$parameters
time002_contract_matches <- all(vapply(c(
  "source_ordering",
  "discrepancy_detection_tolerance_seconds",
  "exclusion_minimum_absolute_discrepancy_seconds",
  "one_hour_target_seconds",
  "one_hour_tolerance_seconds",
  "dst_interpretation"
), function(field) {
  identical(
    as.character(time002_parameters[[field]]),
    as.character(time_semantics_config[[field]])
  )
}, logical(1)))
if (!time002_contract_matches) {
  stop(
    "TIME-002 checklist parameters do not match the analysis configuration.",
    call. = FALSE
  )
}
analysis_binning_parameters <- rule_by_id[["ANALYSIS-001"]]$parameters
declared_rule_contract <- list(
  interval_minutes = analysis_binning_parameters$bin_minutes,
  origin_utc = analysis_binning_parameters$bin_origin_utc,
  closure = analysis_binning_parameters$interval_closure,
  timezone = analysis_binning_parameters$bin_timezone,
  rounding = analysis_binning_parameters$rounding
)
assert_consistent_binning_contracts(list(
  analysis_config = binning_contract,
  checklist_analysis_001 = declared_rule_contract
))
for (rule_id in c("DUP-002", "DUP-003", "TIME-004", "BIN-001")) {
  rule_bin_minutes <- suppressWarnings(as.numeric(
    rule_by_id[[rule_id]]$parameters$bin_minutes
  ))
  if (!identical(rule_bin_minutes, as.numeric(binning_contract$interval_minutes))) {
    stop(
      rule_id,
      " bin_minutes does not match the canonical analysis binning interval.",
      call. = FALSE
    )
  }
}

dup004_parameters <- rule_by_id[["DUP-004"]]$parameters
dup004_sequence_length <- as.integer(
  dup004_parameters$minimum_sequence_length
)
dup004_agreement <- as.numeric(dup004_parameters$minimum_value_agreement)
dup004_interval_minutes <- as.numeric(
  dup004_parameters$expected_interval_minutes
)
dup004_tolerance_seconds <- as.numeric(
  dup004_parameters$interval_tolerance_seconds
)
dup004_shifts <- as.numeric(unlist(
  dup004_parameters$candidate_shift_minutes,
  use.names = FALSE
))
dup004_required_matches <- ceiling(
  dup004_sequence_length * dup004_agreement - 1e-12
)
dup004_maximum_reference_span <-
  (dup004_sequence_length - 1L) *
  (dup004_interval_minutes * 60 + dup004_tolerance_seconds)
dup004_contract_valid <-
  identical(dup004_interval_minutes, as.numeric(binning_contract$interval_minutes)) &&
  identical(dup004_parameters$require_non_overlapping_windows, TRUE) &&
  dup004_required_matches == dup004_sequence_length &&
  length(dup004_shifts) > 0L &&
  all(is.finite(dup004_shifts)) &&
  all(dup004_shifts * 60 > dup004_maximum_reference_span)
if (!dup004_contract_valid) {
  stop(
    paste(
      "DUP-004 must require exact agreement, the canonical cadence, and",
      "strictly nonoverlapping candidate windows."
    ),
    call. = FALSE
  )
}

privacy_policy_path <- file.path(
  analysis_root,
  "config",
  "privacy_release_policy.yaml"
)
if (!file.exists(privacy_policy_path)) {
  stop("The PRIVACY-001 release policy is missing.", call. = FALSE)
}
privacy_policy <- yaml::read_yaml(privacy_policy_path)$privacy_release_policy
privacy_rule <- rule_by_id[["PRIVACY-001"]]
privacy_parameters <- privacy_rule$parameters
privacy_required_report_fields <- c(
  "enumerated_files",
  "manifest_checksum_mismatches",
  "blocked_file_types",
  "content_pattern_findings",
  "allowlisted_content_matches",
  "review_statuses",
  "preflight_status"
)
privacy_parameter_contract <- list(
  policy_id = "cgm-privacy-release-preflight-policy",
  policy_version = "0.1.0",
  require_release_manifest = TRUE,
  require_checksum_match = TRUE,
  require_false_risk_declarations = TRUE,
  require_approved_reviews = TRUE,
  apply_data_use_agreement = TRUE,
  inspect_metadata_and_filenames = TRUE,
  allowlist_requires_pattern_path_and_rationale = TRUE,
  legal_deidentification_determination = FALSE
)
privacy_parameter_matches <- all(vapply(
  names(privacy_parameter_contract),
  function(field) {
    identical(
      as.character(privacy_parameters[[field]]),
      as.character(privacy_parameter_contract[[field]])
    )
  },
  logical(1)
))
privacy_contract_valid <-
  identical(as.character(privacy_rule$implementation_status), "implemented") &&
  identical(as.character(privacy_rule$default_action), "stop_pipeline") &&
  identical(as.character(privacy_policy$id), privacy_parameter_contract$policy_id) &&
  identical(as.character(privacy_policy$version), privacy_parameter_contract$policy_version) &&
  identical(as.character(privacy_policy$checklist_rule_id), "PRIVACY-001") &&
  grepl("not a HIPAA Safe Harbor determination", privacy_policy$claim_boundary, fixed = TRUE) &&
  grepl("or authorization to publish", privacy_policy$claim_boundary, fixed = TRUE) &&
  privacy_parameter_matches &&
  all(privacy_required_report_fields %in% unlist(privacy_rule$report, use.names = FALSE))
if (!privacy_contract_valid) {
  stop(
    paste(
      "PRIVACY-001 must remain a fail-closed manifest, checksum, declaration,",
      "approval, file-type, and bounded-content preflight that makes no legal",
      "de-identification or publication-authorization determination."
    ),
    call. = FALSE
  )
}

value005_config <- validate_value005_parameters(
  config$analysis$value005_sensitivity
)
value005_rule <- rule_by_id[["VALUE-005"]]$parameters
value005_contract_matches <-
  identical(
    sort(unique(as.numeric(unlist(
      value005_rule$boundary_values_mg_dl,
      use.names = FALSE
    )))),
    value005_config$boundary_values_mg_dl
  ) &&
  identical(
    as.integer(value005_rule$neighbor_count_each_side),
    value005_config$neighbor_count_each_side
  ) &&
  identical(
    as.numeric(value005_rule$valid_neighbor_min_mg_dl),
    value005_config$valid_neighbor_min_mg_dl
  ) &&
  identical(
    as.numeric(value005_rule$valid_neighbor_max_mg_dl),
    value005_config$valid_neighbor_max_mg_dl
  ) &&
  identical(as.character(value005_rule$ordering), value005_config$ordering) &&
  identical(
    as.character(value005_rule$timestamp_tie_policy),
    value005_config$timestamp_tie_policy
  )
if (identical(as.character(value005_rule$neighbor_definition), "time_window")) {
  value005_contract_matches <- value005_contract_matches &&
    identical(value005_config$neighbor_definition, "time_window") &&
    identical(
      as.numeric(value005_rule$neighbor_window_minutes_each_side),
      value005_config$neighbor_window_minutes_each_side
    ) &&
    identical(
      as.numeric(value005_rule$cap_distance_mg_dl),
      value005_config$cap_distance_mg_dl
    ) &&
    identical(
      as.numeric(value005_rule$cap_reference_mg_dl$low),
      value005_config$cap_reference_low_mg_dl
    ) &&
    identical(
      as.numeric(value005_rule$cap_reference_mg_dl$high),
      value005_config$cap_reference_high_mg_dl
    )
}
if (!value005_contract_matches) {
  stop(
    "VALUE-005 checklist parameters do not match the analysis configuration.",
    call. = FALSE
  )
}

complete003_config <- validate_complete003_parameters(
  config$analysis$complete003_selective_missingness
)
if (!identical(
  complete003_config$interval_minutes,
  as.numeric(binning_contract$interval_minutes)
)) {
  stop(
    "COMPLETE-003 interval does not match the canonical binning contract.",
    call. = FALSE
  )
}
complete003_rule <- rule_by_id[["COMPLETE-003"]]$parameters
complete003_contract_matches <-
  identical(
    as.numeric(complete003_rule$interval_minutes),
    complete003_config$interval_minutes
  ) &&
  identical(
    as.integer(complete003_rule$gap_onset_minimum_missing_slots),
    complete003_config$gap_onset_minimum_missing_slots
  ) &&
  identical(as.character(complete003_rule$ordering), complete003_config$ordering) &&
  identical(
    as.character(complete003_rule$terminal_interval_policy),
    complete003_config$terminal_interval_policy
  ) &&
  identical(
    as.character(complete003_rule$bin_collision_policy),
    complete003_config$bin_collision_policy
  ) &&
  identical(as.character(complete003_rule$hour_clock), complete003_config$hour_clock) &&
  identical(
    as.integer(complete003_rule$minimum_stratum_transitions),
    complete003_config$minimum_stratum_transitions
  ) &&
  isTRUE(complete003_rule$rate_of_change$require_immediately_preceding_bin) &&
  identical(
    as.numeric(complete003_rule$rate_of_change$stable_threshold_mg_dl_per_min),
    complete003_config$stable_threshold_mg_dl_per_min
  ) &&
  identical(
    as.numeric(complete003_rule$rate_of_change$rapid_threshold_mg_dl_per_min),
    complete003_config$rapid_threshold_mg_dl_per_min
  ) &&
  identical(
    as.numeric(complete003_rule$diagnostic_signal$minimum_absolute_risk_difference_pp),
    complete003_config$minimum_absolute_risk_difference_pp
  ) &&
  identical(
    as.numeric(complete003_rule$diagnostic_signal$risk_ratio_lower),
    complete003_config$risk_ratio_lower
  ) &&
  identical(
    as.numeric(complete003_rule$diagnostic_signal$risk_ratio_upper),
    complete003_config$risk_ratio_upper
  ) &&
  identical(
    unlist(complete003_rule$compare_by, use.names = FALSE),
    c(
      "preceding_glucose_range",
      "preceding_censor_state",
      "preceding_value_semantics",
      "hour_utc",
      "preceding_rate_of_change",
      "device",
      "source_timezone_label"
    )
  )
if (!complete003_contract_matches) {
  stop(
    "COMPLETE-003 checklist parameters do not match the analysis configuration.",
    call. = FALSE
  )
}

rules <- checklist$rules
rule_ids <- vapply(rules, `[[`, character(1), "id")

rule_evidence_ids <- vapply(
  rule_evidence_basis$entries,
  `[[`,
  character(1),
  "rule_id"
)
if (anyDuplicated(rule_evidence_ids) ||
    !setequal(rule_ids, rule_evidence_ids) ||
    length(rule_ids) != length(rule_evidence_ids)) {
  stop(
    "Rule evidence basis must contain every checklist rule exactly once.",
    call. = FALSE
  )
}
if (!identical(
  as.character(rule_evidence_basis$rule_evidence_basis$checklist_id),
  as.character(checklist$checklist$id)
) || !identical(
  as.character(rule_evidence_basis$rule_evidence_basis$checklist_version),
  as.character(checklist$checklist$version)
)) {
  stop("Rule evidence basis references a different checklist.", call. = FALSE)
}

contract_issue_fields <- contract$layers$quality_issues$required_fields
contract_field <- function(name) {
  matches <- vapply(
    contract_issue_fields,
    function(field) identical(field$name, name),
    logical(1)
  )
  if (sum(matches) != 1L) {
    stop("Expected exactly one quality-issues field named ", name, call. = FALSE)
  }
  contract_issue_fields[[which(matches)]]
}

used_actions <- sort(unique(vapply(
  rules,
  `[[`,
  character(1),
  "default_action"
)))
used_scopes <- sort(unique(vapply(rules, `[[`, character(1), "scope")))
contract_actions <- unlist(contract_field("action")$allowed_values, use.names = FALSE)
contract_scopes <- unlist(contract_field("scope")$allowed_values, use.names = FALSE)
contract_results <- unlist(
  contract_field("result_status")$allowed_values,
  use.names = FALSE
)
checklist_results <- unlist(
  checklist$checklist$result_statuses,
  use.names = FALSE
)

unmatched_actions <- setdiff(used_actions, contract_actions)
unmatched_scopes <- setdiff(used_scopes, contract_scopes)
unmatched_results <- setdiff(checklist_results, contract_results)
if (length(unmatched_actions)) {
  stop(
    "Checklist actions missing from the quality-issues contract: ",
    paste(unmatched_actions, collapse = ", "),
    call. = FALSE
  )
}
if (length(unmatched_scopes)) {
  stop(
    "Checklist scopes missing from the quality-issues contract: ",
    paste(unmatched_scopes, collapse = ", "),
    call. = FALSE
  )
}
if (length(unmatched_results)) {
  stop(
    "Checklist result statuses missing from the quality-issues contract: ",
    paste(unmatched_results, collapse = ", "),
    call. = FALSE
  )
}
recommended_issue_fields <- contract$layers$quality_issues$recommended_audit_fields
recommended_issue_names <- vapply(
  recommended_issue_fields,
  `[[`,
  character(1),
  "name"
)
missing_action_audit_fields <- setdiff(
  c("action_applied", "action_note"),
  recommended_issue_names
)
if (length(missing_action_audit_fields)) {
  stop(
    "The quality-issues contract cannot distinguish recommended from applied actions: ",
    paste(missing_action_audit_fields, collapse = ", "),
    call. = FALSE
  )
}

profile_names <- names(profiles$profiles)
default_profile <- profiles$profile_catalog$default_profile
if (!default_profile %in% profile_names) {
  stop("Default profile does not exist: ", default_profile, call. = FALSE)
}
if (!identical(
  as.character(profiles$profile_catalog$checklist_id),
  as.character(checklist$checklist$id)
)) {
  stop("Profile catalog references a different checklist ID.", call. = FALSE)
}
for (profile_name in profile_names) {
  profile <- profiles$profiles[[profile_name]]
  if (!is.null(profile$enabled_rule_ids)) {
    unknown <- setdiff(
      unlist(profile$enabled_rule_ids, use.names = FALSE),
      rule_ids
    )
    if (length(unknown)) {
      stop(
        "Profile ", profile_name, " references unknown rules: ",
        paste(unknown, collapse = ", "),
        call. = FALSE
      )
    }
  }
  unknown_stop_rules <- setdiff(
    unlist(profile$stop_rules, use.names = FALSE),
    rule_ids
  )
  if (length(unknown_stop_rules)) {
    stop(
      "Profile ", profile_name, " has unknown stop rules: ",
      paste(unknown_stop_rules, collapse = ", "),
      call. = FALSE
    )
  }
  if (!profile$default_mode %in%
      unlist(profiles$profile_catalog$supported_modes, use.names = FALSE)) {
    stop("Profile ", profile_name, " uses an unsupported mode.", call. = FALSE)
  }
  regularity_threshold <- suppressWarnings(as.numeric(
    profile$metric_estimand$minimum_pct_intervals_within_device_regularity
  ))
  if (length(regularity_threshold) != 1L || !is.finite(regularity_threshold) ||
      regularity_threshold < 0 || regularity_threshold > 100) {
    stop(
      "Profile ", profile_name,
      " must declare minimum_pct_intervals_within_device_regularity between 0 and 100.",
      call. = FALSE
    )
  }
}

required_dataset_fields <- c(
  "project", "input", "columns", "time", "device", "glucose_unit",
  "profile", "mode", "output_directory"
)
missing_dataset_fields <- setdiff(required_dataset_fields, names(dataset_profile))
if (length(missing_dataset_fields)) {
  stop(
    "Dataset profile example is missing: ",
    paste(missing_dataset_fields, collapse = ", "),
    call. = FALSE
  )
}
required_column_mappings <- c("patient_id", "timestamp", "glucose")
missing_mappings <- setdiff(required_column_mappings, names(dataset_profile$columns))
if (length(missing_mappings)) {
  stop(
    "Dataset profile example lacks column mappings: ",
    paste(missing_mappings, collapse = ", "),
    call. = FALSE
  )
}
if (!dataset_profile$profile %in% profile_names) {
  stop("Dataset profile example selects an unknown profile.", call. = FALSE)
}
resolved_example_device <- resolve_device_profile(dataset_profile, device_registry)
if (!identical(resolved_example_device$id, "unverified")) {
  stop(
    "The public dataset profile example must default to device.profile_id: unverified.",
    call. = FALSE
  )
}
if (!dataset_profile$mode %in%
    unlist(profiles$profile_catalog$supported_modes, use.names = FALSE)) {
  stop("Dataset profile example selects an unsupported mode.", call. = FALSE)
}
if (!identical(tolower(dataset_profile$input$format), "parquet")) {
  stop("Dataset profile example must use Parquet.", call. = FALSE)
}
example_engine <- tolower(as.character(
  dataset_profile$execution$engine %||% "partitioned_hash"
))
if (length(example_engine) != 1L ||
    !example_engine %in% c("in_memory", "partitioned_hash")) {
  stop(
    "Dataset profile example execution.engine must be in_memory or partitioned_hash.",
    call. = FALSE
  )
}
memory_limit_field <- if (example_engine == "partitioned_hash") {
  "max_rows_per_bucket"
} else "max_rows_in_memory"
maximum_rows <- suppressWarnings(as.numeric(
  dataset_profile$execution[[memory_limit_field]]
))
if (length(maximum_rows) != 1L || !is.finite(maximum_rows) || maximum_rows < 1) {
  stop(
    "Dataset profile example must set a positive execution.",
    memory_limit_field,
    ".",
    call. = FALSE
  )
}
if (example_engine == "partitioned_hash") {
  example_batch_size <- suppressWarnings(as.numeric(
    dataset_profile$execution$batch_size
  ))
  if (length(example_batch_size) != 1L ||
      !is.finite(example_batch_size) || example_batch_size < 1) {
    stop(
      "Partitioned dataset profile example must set a positive execution.batch_size.",
      call. = FALSE
    )
  }
  example_fingerprint <- tolower(as.character(
    dataset_profile$execution$input_fingerprint
  ))
  if (length(example_fingerprint) != 1L ||
      !example_fingerprint %in% c("metadata", "md5")) {
    stop(
      "Partitioned dataset profile example input_fingerprint must be metadata or md5.",
      call. = FALSE
    )
  }
  if (!identical(dataset_profile$execution$keep_staging, FALSE)) {
    stop(
      "Partitioned dataset profile example must default to keep_staging: false.",
      call. = FALSE
    )
  }
  if (!identical(
    dataset_profile$execution$protected_output_confirmed,
    FALSE
  )) {
    stop(
      paste(
        "The public dataset profile example must leave",
        "protected_output_confirmed: false until the analyst reviews the",
        "footer-only preflight."
      ),
      call. = FALSE
    )
  }
  for (multiplier_field in c(
    "staging_storage_multiplier",
    "output_storage_multiplier"
  )) {
    multiplier <- suppressWarnings(as.numeric(
      dataset_profile$execution[[multiplier_field]]
    ))
    if (length(multiplier) != 1L || !is.finite(multiplier) || multiplier <= 0) {
      stop(
        "Partitioned dataset profile example must set a positive execution.",
        multiplier_field,
        ".",
        call. = FALSE
      )
    }
  }
}

verification_entries <- verification$entries
if (!identical(
  as.character(verification$verification_registry$checklist_version),
  as.character(checklist$checklist$version)
)) {
  stop(
    "Verification registry checklist version does not match the master checklist.",
    call. = FALSE
  )
}
verification_ids <- vapply(
  verification_entries,
  `[[`,
  character(1),
  "rule_id"
)
if (anyDuplicated(verification_ids)) {
  stop("Verification registry rule IDs must be unique.", call. = FALSE)
}
unknown_verification_ids <- setdiff(verification_ids, rule_ids)
if (length(unknown_verification_ids)) {
  stop(
    "Verification registry references unknown rules: ",
    paste(unknown_verification_ids, collapse = ", "),
    call. = FALSE
  )
}
allowed_verification_statuses <- names(verification$verification_registry$statuses)
observed_verification_statuses <- unique(vapply(
  verification_entries,
  `[[`,
  character(1),
  "verification_status"
))
unknown_verification_statuses <- setdiff(
  observed_verification_statuses,
  allowed_verification_statuses
)
if (length(unknown_verification_statuses)) {
  stop(
    "Verification registry uses unknown statuses: ",
    paste(unknown_verification_statuses, collapse = ", "),
    call. = FALSE
  )
}
if (!verification$verification_registry$default_for_unlisted_rule %in%
    allowed_verification_statuses) {
  stop("Verification registry default status is undeclared.", call. = FALSE)
}

evidence_path_policy <- verification$verification_registry$evidence_path_policy
if (!identical(evidence_path_policy$distributed_paths_must_exist, TRUE)) {
  stop(
    "Verification policy must require distributed evidence paths to exist.",
    call. = FALSE
  )
}
declared_non_distributed_paths <- unlist(
  evidence_path_policy$non_distributed_paths,
  use.names = FALSE
)
if (anyNA(declared_non_distributed_paths) ||
    any(!nzchar(declared_non_distributed_paths)) ||
    anyDuplicated(declared_non_distributed_paths)) {
  stop(
    "Declared non-distributed evidence paths must be unique and nonempty.",
    call. = FALSE
  )
}
all_verification_evidence_paths <- unique(unlist(
  lapply(verification_entries, `[[`, "evidence_paths"),
  use.names = FALSE
))
unknown_non_distributed_paths <- setdiff(
  declared_non_distributed_paths,
  all_verification_evidence_paths
)
if (length(unknown_non_distributed_paths)) {
  stop(
    "Non-distributed evidence policy lists unreferenced paths: ",
    paste(unknown_non_distributed_paths, collapse = ", "),
    call. = FALSE
  )
}
verification_root <- dirname(verification_path)
locally_available_evidence <- file.exists(file.path(
  verification_root,
  all_verification_evidence_paths
))
missing_verification_evidence_paths <- all_verification_evidence_paths[
  !locally_available_evidence
]
undeclared_missing_evidence_paths <- setdiff(
  missing_verification_evidence_paths,
  declared_non_distributed_paths
)
if (length(undeclared_missing_evidence_paths)) {
  stop(
    "Verification evidence paths are missing without a non-distributed declaration: ",
    paste(undeclared_missing_evidence_paths, collapse = ", "),
    call. = FALSE
  )
}

entry_by_id <- stats::setNames(verification_entries, verification_ids)
default_verification <- verification$verification_registry$default_for_unlisted_rule
matrix_rows <- lapply(rules, function(rule) {
  entry <- entry_by_id[[rule$id]]
  status <- if (is.null(entry)) default_verification else entry$verification_status
  evidence_paths <- if (is.null(entry)) character() else
    unlist(entry$evidence_paths, use.names = FALSE)
  local_evidence <- file.exists(file.path(verification_root, evidence_paths))
  handlers <- if (is.null(entry)) character() else
    unlist(entry$repository_handlers, use.names = FALSE)
  datasets <- if (is.null(entry)) character() else
    unlist(entry$evaluated_datasets, use.names = FALSE)
  status_claim <- if (
    identical(status, "not_verified") &&
      !identical(as.character(rule$implementation_status), "proposed")
  ) {
    "marked implemented but no repository verification registered"
  } else {
    switch(
      status,
      controlled_benchmark_passed = "implemented; controlled verification only",
      workflow_smoke_test_passed = "implemented; synthetic smoke evidence",
      partially_evaluated = "partial implementation/evidence only",
      not_verified = "proposed or unverified; do not claim as implemented",
      "unclassified"
    )
  }
  data.frame(
    rule_id = rule$id,
    label = rule$label,
    category = rule$category,
    scope = rule$scope,
    severity = rule$severity,
    certainty = rule$certainty,
    automation = rule$automation,
    default_action = rule$default_action,
    action_family = checklist$checklist$action_families[[rule$default_action]],
    catalog_implementation_status = as.character(rule$implementation_status),
    repository_verification_status = status,
    repository_handlers = paste(handlers, collapse = ";"),
    evaluated_datasets = paste(datasets, collapse = ";"),
    evidence_count = length(evidence_paths),
    locally_available_evidence_count = sum(local_evidence),
    declared_non_distributed_evidence_count = sum(
      !local_evidence & evidence_paths %in% declared_non_distributed_paths
    ),
    status_claim = status_claim,
    claim_boundary = if (is.null(entry)) "No repository verification evidence registered." else entry$claim_boundary,
    stringsAsFactors = FALSE
  )
})
implementation_matrix <- dplyr::bind_rows(matrix_rows)

collapse_rule_field <- function(value) {
  paste(unlist(value, use.names = FALSE), collapse = " | ")
}
serialize_rule_parameters <- function(value) {
  if (is.null(value) || !length(value)) return("")
  as.character(jsonlite::toJSON(
    value,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA
  ))
}
checklist_export_rows <- lapply(rules, function(rule) {
  data.frame(
    rule_id = rule$id,
    label = rule$label,
    category = rule$category,
    scope = rule$scope,
    severity = rule$severity,
    certainty = rule$certainty,
    implementation_status = as.character(rule$implementation_status),
    automation = rule$automation,
    required_fields = collapse_rule_field(rule$required_fields),
    detection = rule$detection,
    parameters = serialize_rule_parameters(rule$parameters),
    default_action = rule$default_action,
    modifies = rule$modifies,
    clinical_risk = collapse_rule_field(rule$clinical_risk),
    report = collapse_rule_field(rule$report),
    stringsAsFactors = FALSE
  )
})
checklist_export <- dplyr::bind_rows(checklist_export_rows)

output_root <- resolve_config_path(
  config$outputs$configuration_validation_dir,
  config$.config_path,
  must_work = FALSE
)
run <- timestamped_run_directory(output_root, "configuration-validation")
matrix_output <- resolve_config_path(
  config$outputs$rule_implementation_matrix_csv,
  config$.config_path,
  must_work = FALSE
)
checklist_output <- resolve_config_path(
  config$outputs$checklist_csv,
  config$.config_path,
  must_work = FALSE
)
dir.create(dirname(matrix_output), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(checklist_output), recursive = TRUE, showWarnings = FALSE)
utils::write.csv(checklist_export, checklist_output, row.names = FALSE, na = "")
utils::write.csv(
  checklist_export,
  file.path(run$output_directory, "cgm_quality_checklist.csv"),
  row.names = FALSE,
  na = ""
)
utils::write.csv(implementation_matrix, matrix_output, row.names = FALSE, na = "")
utils::write.csv(
  implementation_matrix,
  file.path(run$output_directory, "rule_implementation_matrix.csv"),
  row.names = FALSE,
  na = ""
)

count_named <- function(values) {
  counts <- table(values)
  stats::setNames(as.list(as.integer(counts)), names(counts))
}
summary <- list(
  run_id = run$run_id,
  validation_status = "passed",
  checklist_id = checklist$checklist$id,
  checklist_version = checklist$checklist$version,
  data_contract_id = contract$contract$id,
  data_contract_version = contract$contract$version,
  profile_catalog_version = profiles$profile_catalog$version,
  device_profile_registry_version = device_registry$device_profile_registry$version,
  clinical_metric_registry_version =
    clinical_metric_registry_object$clinical_metric_registry$version,
  interoperability_crosswalk_version =
    crosswalk_header$version,
  verification_registry_version = verification$verification_registry$version,
  rule_evidence_basis_version = rule_evidence_basis$rule_evidence_basis$version,
  counts = list(
    rules = length(rule_ids),
    categories = length(unique(vapply(rules, `[[`, character(1), "category"))),
    profiles = length(profile_names),
    device_profiles = length(device_registry$profiles),
    clinical_metrics = length(clinical_metric_registry_object$metrics),
    clinical_event_definitions = length(
      clinical_metric_registry_object$event_definitions
    ),
    clinical_targets = length(clinical_metric_registry_object$clinical_targets),
    interoperability_range_components = length(range_components),
    rules_with_registered_evidence = length(verification_ids),
    rules_without_registered_evidence = length(setdiff(rule_ids, verification_ids))
  ),
  implementation_status = count_named(
    implementation_matrix$catalog_implementation_status
  ),
  verification_status = count_named(
    implementation_matrix$repository_verification_status
  ),
  cross_file_checks = list(
    checklist_values_declared = TRUE,
    checklist_actions_allowed_by_contract = TRUE,
    checklist_scopes_allowed_by_contract = TRUE,
    result_statuses_harmonized = TRUE,
    audit_actions_distinguish_recommendation_from_application = TRUE,
    profile_rule_references_resolve = TRUE,
    device_profile_rule_references_resolve = TRUE,
    device_profile_parameters_are_internally_consistent = TRUE,
    clinical_metric_references_resolve = TRUE,
    clinical_metric_calculations_are_typed = TRUE,
    clinical_event_definitions_resolve = TRUE,
    clinical_event_configuration_matches = TRUE,
    clinical_event_gap_interpolation_is_disabled = TRUE,
    clinical_event_duplicate_timestamps_stop = TRUE,
    clinical_event_sensitivity_excludes_boundary_censored_events = TRUE,
    clinical_metric_ranges_match_analysis_configuration = TRUE,
    clinical_metric_sets_and_units_match_data_contract = TRUE,
    clinical_targets_match_analysis_configuration = TRUE,
    interoperability_local_contract_and_metric_registry_match = TRUE,
    interoperability_metric_references_resolve = TRUE,
    interoperability_five_range_components_are_exact_and_unique = TRUE,
    interoperability_cumulative_ranges_are_not_mislabeled_as_components = TRUE,
    interoperability_full_summary_is_fail_closed = TRUE,
    interoperability_conformance_claim_is_false = TRUE,
    project_change_thresholds_are_not_labeled_as_universal_mcids = TRUE,
    patient_pairing_policy_is_fail_closed_and_attrition_aware = TRUE,
    patient_pairing_configuration_matches_data_contract = TRUE,
    bootstrap_parameters_are_valid = TRUE,
    dataset_profile_device_reference_resolves = TRUE,
    public_example_defaults_to_unverified_device = TRUE,
    verification_rule_references_resolve = TRUE,
    verification_checklist_version_matches = TRUE,
    verification_evidence_paths_are_classified = TRUE,
    distributed_verification_evidence_paths_resolve = TRUE,
    non_distributed_verification_evidence_paths_are_declared = TRUE,
    rule_evidence_basis_covers_every_rule = TRUE,
    rule_evidence_basis_checklist_version_matches = TRUE,
    dataset_profile_is_minimal_and_valid = TRUE,
    dataset_profile_has_explicit_memory_limit = TRUE,
    dataset_profile_defaults_to_removed_staging = TRUE,
    dataset_profile_requires_protected_output_confirmation = TRUE,
    dataset_profile_has_storage_reserve_multipliers = TRUE,
    json_schema_documents_are_well_formed_draft_2020_12 = TRUE,
    analyst_yaml_editor_schema_hint_matches_declared_path = TRUE,
    clinical_metric_yaml_editor_schema_hint_matches_declared_path = TRUE,
    interoperability_yaml_editor_schema_hint_matches_declared_path = TRUE,
    profile_regularity_thresholds_are_bounded = TRUE,
    canonical_binning_contract_is_valid = TRUE,
    analysis_001_matches_canonical_binning_contract = TRUE,
    priority_rule_bin_intervals_match = TRUE,
    dup004_exact_regular_nonoverlap_contract_is_valid = TRUE,
    value005_analysis_parameters_are_valid = TRUE,
    value005_checklist_matches_analysis_parameters = TRUE,
    complete003_analysis_parameters_are_valid = TRUE,
    complete003_interval_matches_canonical_binning = TRUE,
    complete003_checklist_matches_analysis_parameters = TRUE
  ),
  outputs = list(
    stable_checklist_csv = checklist_output,
    run_checklist_csv = file.path(
      run$output_directory,
      "cgm_quality_checklist.csv"
    ),
    stable_rule_implementation_matrix = matrix_output,
    run_rule_implementation_matrix = file.path(
      run$output_directory,
      "rule_implementation_matrix.csv"
    )
  ),
  source_checksums = list(
    checklist_md5 = unname(tools::md5sum(resolve_config_path(
      config$project$checklist_path,
      config$.config_path,
      must_work = TRUE
    ))),
    data_contract_md5 = unname(tools::md5sum(resolve_config_path(
      config$project$data_contract_path,
      config$.config_path,
      must_work = TRUE
    ))),
    profiles_md5 = unname(tools::md5sum(profiles_path)),
    device_profiles_md5 = unname(tools::md5sum(
      device_registry$.registry_path
    )),
    clinical_metrics_md5 = unname(tools::md5sum(
      clinical_metric_registry_object$.registry_path
    )),
    interoperability_crosswalk_md5 = unname(tools::md5sum(
      interoperability_crosswalk_path
    )),
    verification_registry_md5 = unname(tools::md5sum(verification_path)),
    rule_evidence_basis_md5 = unname(tools::md5sum(rule_evidence_basis_path)),
    dataset_profile_example_md5 = unname(tools::md5sum(dataset_profile_path)),
    checklist_schema_md5 = unname(tools::md5sum(checklist_schema_path)),
    dataset_profile_schema_md5 = unname(tools::md5sum(
      dataset_profile_schema_path
    )),
    device_profiles_schema_md5 = unname(tools::md5sum(
      device_profiles_schema_path
    )),
    clinical_metrics_schema_md5 = unname(tools::md5sum(
      clinical_metrics_schema_path
    )),
    interoperability_crosswalk_schema_md5 = unname(tools::md5sum(
      interoperability_crosswalk_schema_path
    ))
  )
)
yaml::write_yaml(
  summary,
  file.path(run$output_directory, "validation_summary.yaml")
)
yaml::write_yaml(
  list(run_id = run$run_id, output_directory = run$output_directory),
  file.path(output_root, "latest_run.yaml")
)

cat("CGM configuration validation passed\n")
cat("Rules:", length(rule_ids), "\n")
cat("Profiles:", length(profile_names), "\n")
cat("Rules with registered evidence:", length(verification_ids), "\n")
cat("Checklist CSV:", checklist_output, "\n")
cat("Implementation matrix:", matrix_output, "\n")
cat("Validation summary:", file.path(
  run$output_directory,
  "validation_summary.yaml"
), "\n")
