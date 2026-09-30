#!/usr/bin/env Rscript

suppressPackageStartupMessages(library(yaml))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
project_root <- dirname(analysis_root)

protocol <- read_yaml(file.path(
  analysis_root, "config", "adjudication_protocol.yaml"
))
checklist <- read_yaml(file.path(
  analysis_root, "config", "cgm_quality_checklist.yaml"
))
registry <- read_yaml(file.path(
  analysis_root, "config", "evidence_registry.yaml"
))

governed_ids <- unlist(protocol$protocol$governed_rule_ids, use.names = FALSE)
checklist_ids <- vapply(checklist$rules, `[[`, character(1), "id")

stopifnot(
  identical(protocol$protocol$id, "cgm-quality-finding-adjudication"),
  identical(protocol$protocol$status, "prespecified_not_executed"),
  identical(
    as.character(protocol$protocol$evidence_registry_version),
    as.character(registry$registry$version)
  ),
  length(governed_ids) == 5L,
  !anyDuplicated(governed_ids),
  all(governed_ids %in% checklist_ids),
  setequal(names(protocol$rule_pathways), governed_ids),
  protocol$review$minimum_independent_reviewers >= 3L,
  isTRUE(protocol$review$primary_pass$independent),
  isTRUE(protocol$review$primary_pass$blinded_to_algorithm_output),
  isTRUE(protocol$review$primary_pass$blinded_to_other_ratings),
  isTRUE(protocol$review$primary_pass$blinded_to_downstream_metric_change),
  isTRUE(protocol$review$primary_pass$ratings_frozen_before_discussion),
  isTRUE(protocol$review$adjudication_pass$preserve_original_disagreement),
  isTRUE(protocol$review$adjudication_pass$never_force_indeterminate_to_binary),
  all(c("indeterminate", "not_assessable") %in%
    protocol$labels$signature_presence),
  identical(
    unlist(
      protocol$analysis$reference_based_performance$allowed_reference_tiers,
      use.names = FALSE
    ),
    c("tier_1_deterministic_truth", "tier_2_source_confirmed")
  ),
  identical(
    protocol$promotion_gates$signal_rule_default,
    "remain_manual_review_until_action_gate_passes"
  )
)

signal_ids <- c("SIGNAL-001", "SIGNAL-002", "SIGNAL-003")
stopifnot(all(vapply(signal_ids, function(rule_id) {
  identical(protocol$rule_pathways[[rule_id]]$default_action, "manual_review")
}, logical(1))))

cat(
  "Adjudication protocol test passed:", length(governed_ids),
  "governed rules; blinded independent review; indeterminate labels retained;",
  "reference-based accuracy restricted to tiers 1 and 2.\n"
)
