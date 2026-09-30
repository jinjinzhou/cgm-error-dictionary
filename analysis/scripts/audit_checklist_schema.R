#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))

checklist_path <- file.path(
  analysis_root,
  "config",
  "cgm_quality_checklist.yaml"
)
contract_path <- file.path(
  analysis_root,
  "config",
  "data_contract.yaml"
)

checklist <- yaml::read_yaml(checklist_path)
contract <- yaml::read_yaml(contract_path)
rules <- checklist$rules

required_rule_fields <- c(
  "id",
  "label",
  "category",
  "scope",
  "severity",
  "certainty",
  "implementation_status",
  "automation",
  "required_fields",
  "detection",
  "parameters",
  "default_action",
  "modifies",
  "clinical_risk",
  "report"
)

value_or_missing <- function(rule, field) {
  if (field %in% names(rule)) "present" else "missing"
}

rule_frame <- do.call(rbind, lapply(rules, function(rule) {
  data.frame(
    id = rule$id,
    category = rule$category,
    scope = rule$scope,
    severity = rule$severity,
    certainty = rule$certainty,
    implementation_status = rule$implementation_status,
    automation_value = as.character(rule$automation),
    automation_type = class(rule$automation)[[1]],
    default_action = rule$default_action,
    missing_required_metadata = paste(
      required_rule_fields[
        vapply(
          required_rule_fields,
          function(field) value_or_missing(rule, field) == "missing",
          logical(1)
        )
      ],
      collapse = ";"
    ),
    clinical_risk_count = length(rule$clinical_risk),
    report_field_count = length(rule$report),
    stringsAsFactors = FALSE
  )
}))

declared_actions <- unlist(
  checklist$checklist$actions,
  use.names = FALSE
)
used_actions <- sort(unique(rule_frame$default_action))
contract_actions <- unlist(
  contract$layers$quality_issues$required_fields[[4]]$allowed_values,
  use.names = FALSE
)
contract_scopes <- unlist(
  contract$layers$quality_issues$required_fields[[3]]$allowed_values,
  use.names = FALSE
)

cat("CGM CHECKLIST STRUCTURE AUDIT\n")
cat("Checklist:", checklist$checklist$id, "\n")
cat("Version:", checklist$checklist$version, "\n")
cat("Rules:", nrow(rule_frame), "\n")
cat("Unique rule IDs:", length(unique(rule_frame$id)), "\n")
cat("Categories:", length(unique(rule_frame$category)), "\n\n")

cat("IMPLEMENTATION STATUS\n")
print(as.data.frame(table(rule_frame$implementation_status)))
cat("\nSEVERITY\n")
print(as.data.frame(table(rule_frame$severity)))
cat("\nCERTAINTY\n")
print(as.data.frame(table(rule_frame$certainty)))
cat("\nCATEGORY\n")
print(as.data.frame(table(rule_frame$category)))

cat("\nMISSING REQUIRED RULE METADATA\n")
missing_metadata <- rule_frame[
  nzchar(rule_frame$missing_required_metadata),
  c("id", "missing_required_metadata")
]
if (nrow(missing_metadata)) {
  print(missing_metadata, row.names = FALSE)
} else {
  cat("None\n")
}

cat("\nDUPLICATE RULE IDS\n")
duplicate_ids <- unique(rule_frame$id[duplicated(rule_frame$id)])
if (length(duplicate_ids)) {
  print(duplicate_ids)
} else {
  cat("None\n")
}

cat("\nACTION VOCABULARY\n")
cat("Declared in checklist:", paste(sort(declared_actions), collapse = ", "), "\n")
cat("Used by rules:", paste(used_actions, collapse = ", "), "\n")
cat(
  "Used but not declared:",
  paste(setdiff(used_actions, declared_actions), collapse = ", "),
  "\n"
)
cat(
  "Used but not allowed by quality-issues contract:",
  paste(setdiff(used_actions, contract_actions), collapse = ", "),
  "\n"
)

cat("\nSCOPE VOCABULARY\n")
used_scopes <- sort(unique(rule_frame$scope))
cat("Used by rules:", paste(used_scopes, collapse = ", "), "\n")
cat(
  "Used but not allowed by quality-issues contract:",
  paste(setdiff(used_scopes, contract_scopes), collapse = ", "),
  "\n"
)

cat("\nAUTOMATION FIELD TYPES\n")
print(as.data.frame(table(
  rule_frame$automation_type,
  rule_frame$automation_value
)))

cat("\nRULES WITHOUT CLINICAL-RISK OR REPORTING ITEMS\n")
incomplete_lists <- rule_frame[
  rule_frame$clinical_risk_count == 0 |
    rule_frame$report_field_count == 0,
  c("id", "clinical_risk_count", "report_field_count")
]
if (nrow(incomplete_lists)) {
  print(incomplete_lists, row.names = FALSE)
} else {
  cat("None\n")
}

cat("\nGOVERNANCE AND EXECUTION METADATA\n")
cat(
  "Catalog governance defaults present:",
  !is.null(checklist$checklist$governance_defaults),
  "\n"
)
cat(
  "Action-family mappings complete:",
  setequal(
    names(checklist$checklist$action_families),
    unlist(checklist$checklist$actions, use.names = FALSE)
  ),
  "\n"
)
cat(
  "Verification registry:",
  checklist$checklist$governance_defaults$verification_registry,
  "\n"
)
cat(
  "Result statuses:",
  paste(checklist$checklist$result_statuses, collapse = ", "),
  "\n"
)
