# Deterministic decision engine: classify a completed audit run against the
# governed cleaning decision policy and produce a machine-readable verdict.
#
# The engine is intentionally free of model or heuristic judgment. Every
# verdict is a pure function of (audit outputs, policy file, checklist), so a
# rerun on the same inputs produces the same decision. Anything the policy
# does not explicitly classify routes to human review (fail closed).

`%||%` <- function(x, y) if (is.null(x)) y else x

decision_scalar_text <- function(value, name) {
  if (is.null(value) || length(value) != 1L || is.na(value) || !nzchar(as.character(value))) {
    stop("Decision input `", name, "` must be one nonempty text value.", call. = FALSE)
  }
  as.character(value)
}

read_decision_policy <- function(policy_path) {
  policy <- yaml::read_yaml(policy_path)
  if (is.null(policy$policy$id) || !identical(policy$policy$id, "cgm-cleaning-decision-policy")) {
    stop("The policy file is not a cgm-cleaning-decision-policy document: ", policy_path, call. = FALSE)
  }
  for (section in c("enforcement", "blocking", "auto_clean_rules", "burden_limits")) {
    if (is.null(policy[[section]])) {
      stop("The policy file is missing the `", section, "` section: ", policy_path, call. = FALSE)
    }
  }
  policy$source_path <- normalizePath(policy_path)
  policy$source_md5 <- unname(tools::md5sum(policy$source_path))
  policy
}

load_audit_run <- function(run_directory, policy) {
  run_directory <- normalizePath(run_directory, mustWork = TRUE)
  required <- unlist(policy$required_decision_inputs, use.names = FALSE)
  missing <- required[!file.exists(file.path(run_directory, required))]
  if (length(missing)) {
    stop(
      "The audit run directory is missing required decision inputs: ",
      paste(missing, collapse = ", "), " in ", run_directory,
      call. = FALSE
    )
  }
  summary_rows <- data.table::fread(file.path(run_directory, "quality_summary.csv"))
  issues <- data.table::setDT(arrow::read_parquet(file.path(run_directory, "quality_issues.parquet")))
  dataset_summary <- data.table::fread(file.path(run_directory, "dataset_summary.csv"))
  manifest <- yaml::read_yaml(file.path(run_directory, "run_manifest.yaml"))
  interval_path <- file.path(run_directory, "participant_interval_profile.parquet")
  interval_profile <- if (file.exists(interval_path)) {
    data.table::setDT(arrow::read_parquet(interval_path))
  } else {
    NULL
  }
  input_checksums <- vapply(
    file.path(run_directory, required),
    function(path) unname(tools::md5sum(path)),
    character(1)
  )
  list(
    run_directory = run_directory,
    summary = summary_rows,
    issues = issues,
    dataset_summary = dataset_summary,
    manifest = manifest,
    interval_profile = interval_profile,
    input_checksums = stats::setNames(input_checksums, required)
  )
}

# NOTE: rule_config fields are read with [[ ]] because $ would partially
# match (for example expected_issue_reason would find
# expected_issue_reason_prefix).
decision_condition_failures <- function(rule_config, rule_summary, rule_issues,
                                        audit, policy) {
  failures <- character()
  expected_reason <- rule_config[["expected_issue_reason"]]
  expected_prefix <- rule_config[["expected_issue_reason_prefix"]]
  if (!is.null(expected_reason)) {
    unexpected <- unique(rule_issues$reason[!rule_issues$reason %in% expected_reason])
    if (length(unexpected)) {
      failures <- c(failures, paste0(
        "Issue reason not covered by the approved policy variant: ",
        paste(unexpected, collapse = " | ")
      ))
    }
  } else if (!is.null(expected_prefix)) {
    unmatched <- unique(rule_issues$reason[!startsWith(rule_issues$reason, expected_prefix)])
    if (length(unmatched)) {
      failures <- c(failures, paste0(
        "Issue reason does not match the approved policy prefix: ",
        paste(unmatched, collapse = " | ")
      ))
    }
  }
  if (isTRUE(rule_config[["require_verified_device_profile"]])) {
    accepted <- unlist(
      policy$enforcement$accepted_device_verification_statuses %||% character(),
      use.names = FALSE
    )
    device_status <- as.character(audit$dataset_summary$device_verification_status[[1]] %||% "unknown")
    if (!device_status %in% accepted) {
      failures <- c(failures, paste0(
        "Device profile verification status is `", device_status,
        "`; this action requires one of: ", paste(accepted, collapse = ", "), "."
      ))
    }
  }
  max_pct <- rule_config[["max_affected_record_pct"]]
  if (!is.null(max_pct)) {
    observed_pct <- as.numeric(rule_summary$affected_record_pct[[1]])
    if (is.finite(observed_pct) && observed_pct > as.numeric(max_pct)) {
      failures <- c(failures, sprintf(
        "Affected records are %.3f%% of rows, above the per-rule limit of %s%%.",
        observed_pct, max_pct
      ))
    }
  }
  failures
}

estimate_participant_burden <- function(plan_issue_rows, interval_profile) {
  if (is.null(interval_profile) || !nrow(plan_issue_rows)) return(NULL)
  attributable <- plan_issue_rows[
    !is.na(patient_id) & nzchar(patient_id),
    .(estimated_excluded_records = sum(affected_record_count, na.rm = TRUE)),
    by = patient_id
  ]
  if (!nrow(attributable)) return(NULL)
  merged <- merge(
    attributable,
    interval_profile[, .(patient_id, n_records_with_valid_time)],
    by = "patient_id",
    all.x = TRUE
  )
  merged[, estimated_excluded_pct := ifelse(
    is.finite(n_records_with_valid_time) & n_records_with_valid_time > 0,
    100 * estimated_excluded_records / n_records_with_valid_time,
    NA_real_
  )]
  merged[]
}

# Core classification. Returns the full decision object (a list ready for
# yaml::write_yaml) without writing anything.
evaluate_cleaning_decision <- function(audit, policy, checklist) {
  summary_rows <- data.table::copy(audit$summary)
  issues <- data.table::copy(audit$issues)
  enforcement <- policy$enforcement
  blockers <- character()
  human_items <- list()
  review_items <- list()
  plan <- list()

  add_human <- function(rule_id, reason, details = NULL) {
    human_items[[length(human_items) + 1L]] <<- list(
      rule_id = rule_id, reason = reason, details = details
    )
  }
  add_review <- function(rule_id, note, finding_count, affected_records, default_action) {
    review_items[[length(review_items) + 1L]] <<- list(
      rule_id = rule_id,
      note = note,
      finding_count = as.integer(finding_count),
      affected_records = as.numeric(affected_records),
      catalog_default_action = default_action
    )
  }

  # 1. Audit-level gates.
  manifest_status <- audit$manifest$status %||% "missing"
  if (identical(manifest_status, "blocked")) {
    blockers <- c(blockers, paste0(
      "The audit run itself was blocked: ", audit$manifest$reason %||% "no reason recorded."
    ))
  }
  if (!identical(audit$manifest$mode %||% "", "audit_only")) {
    blockers <- c(blockers, "The referenced run was not an audit_only run; refusing to build on it.")
  }
  input_rows <- as.numeric(audit$dataset_summary$rows[[1]] %||% NA_real_)
  if (is.finite(input_rows) && input_rows <= 0) {
    blockers <- c(blockers, paste0(
      "The audited input contains zero rows. An empty extract is an intake ",
      "or upstream problem to investigate; it must not be classified as ",
      "clean."
    ))
  }
  checklist_version <- as.character(audit$manifest$versions$checklist %||% "unknown")
  # The in-memory runner records `audit_runner`; the partitioned runner
  # records `partitioned_audit_runner`. Both implement audit runner 0.2.0.
  runner_version <- as.character(
    audit$manifest$versions$audit_runner %||%
      audit$manifest$versions$partitioned_audit_runner %||%
      "unknown"
  )
  if (!checklist_version %in% unlist(policy$policy$compatible_checklist_versions)) {
    blockers <- c(blockers, paste0(
      "Checklist version ", checklist_version,
      " is not covered by policy version ", policy$policy$version, "."
    ))
  }
  if (!runner_version %in% unlist(policy$policy$compatible_audit_runner_versions)) {
    blockers <- c(blockers, paste0(
      "Audit runner version ", runner_version,
      " is not covered by policy version ", policy$policy$version, "."
    ))
  }

  # 2. Stop-class and error findings.
  stop_ids <- unlist(policy$blocking$stop_rule_ids, use.names = FALSE)
  stop_hits <- summary_rows[rule_id %in% stop_ids & result_status %in% c("failed", "warning", "error")]
  if (nrow(stop_hits)) {
    blockers <- c(blockers, paste0(
      "Stop-class rule findings: ",
      paste(sprintf("%s (%s)", stop_hits$rule_id, stop_hits$result_status), collapse = ", ")
    ))
  }
  if (isTRUE(policy$blocking$error_status_blocks)) {
    error_rules <- summary_rows[result_status == "error", rule_id]
    if (length(error_rules)) {
      blockers <- c(blockers, paste0(
        "Audit execution errors on: ", paste(error_rules, collapse = ", ")
      ))
    }
  }
  intake_ids <- unlist(policy$blocking$intake_rule_ids, use.names = FALSE)
  intake_hits <- summary_rows[rule_id %in% intake_ids & result_status == "failed"]
  if (nrow(intake_hits)) {
    blockers <- c(blockers, paste0(
      "File-intake rules failed, so no trustworthy row population exists: ",
      paste(intake_hits$rule_id, collapse = ", ")
    ))
  }

  # 3. Classify every rule that produced findings or a non-clean status.
  auto_rules <- policy$auto_clean_rules
  standardize_rules <- policy$standardize_rules %||% list()
  non_blocking_ids <- vapply(
    policy$non_blocking_rules %||% list(),
    function(x) as.character(x$rule_id),
    character(1)
  )
  non_blocking_notes <- stats::setNames(
    vapply(policy$non_blocking_rules %||% list(), function(x) as.character(x$reason), character(1)),
    non_blocking_ids
  )
  actionable <- summary_rows[
    result_status %in% c("failed", "warning") & !rule_id %in% c(stop_ids, intake_ids)
  ]

  for (row_index in seq_len(nrow(actionable))) {
    rule_row <- actionable[row_index]
    id <- rule_row$rule_id
    rule_issues <- issues[rule_id == id]
    if (id %in% names(auto_rules)) {
      config <- auto_rules[[id]]
      failures <- decision_condition_failures(config, rule_row, rule_issues, audit, policy)
      if (length(failures)) {
        add_human(id, paste0(
          "Findings exist but the approved automatic conditions were not met."
        ), details = failures)
      } else {
        plan[[length(plan) + 1L]] <- list(
          rule_id = id,
          action = config[["action"]],
          keep_rule = config[["keep_rule"]],
          certainty = rule_row$certainty,
          finding_count = as.integer(rule_row$finding_count),
          planned_excluded_records = as.numeric(rule_row$affected_records),
          affected_record_pct = as.numeric(rule_row$affected_record_pct),
          matches_catalog_default = isTRUE(config[["matches_catalog_default"]]),
          catalog_default_action = config[["catalog_default_action"]] %||% rule_row$default_action,
          policy_override_reason = config[["override_reason"]]
        )
      }
    } else if (id %in% names(standardize_rules)) {
      config <- standardize_rules[[id]]
      allowed_statuses <- unlist(
        config[["applies_when_result_status"]] %||% c("failed", "warning")
      )
      failures <- decision_condition_failures(config, rule_row, rule_issues, audit, policy)
      if (!rule_row$result_status %in% allowed_statuses) {
        add_human(id, paste0(
          "Result status `", rule_row$result_status,
          "` is outside the standardizable statuses (",
          paste(allowed_statuses, collapse = ", "), ")."
        ))
      } else if (length(failures)) {
        add_human(id, "Standardization conditions were not met.", details = failures)
      } else {
        plan[[length(plan) + 1L]] <- list(
          rule_id = id,
          action = "standardize",
          certainty = rule_row$certainty,
          finding_count = as.integer(rule_row$finding_count),
          planned_excluded_records = 0,
          affected_record_pct = as.numeric(rule_row$affected_record_pct),
          matches_catalog_default = isTRUE(config[["matches_catalog_default"]]),
          catalog_default_action = config[["catalog_default_action"]] %||% rule_row$default_action,
          policy_override_reason = config[["note"]]
        )
        if (id %in% non_blocking_ids) {
          add_review(id, non_blocking_notes[[id]], rule_row$finding_count,
                     rule_row$affected_records, rule_row$default_action)
        }
      }
    } else if (id %in% non_blocking_ids) {
      add_review(id, non_blocking_notes[[id]], rule_row$finding_count,
                 rule_row$affected_records, rule_row$default_action)
    } else {
      add_human(id, paste0(
        "Rule `", id, "` (", rule_row$certainty, ", default action ",
        rule_row$default_action, ") has findings and is not in the approved ",
        "automatic envelope."
      ), details = rule_row$status_reason)
    }
  }

  # 4. Burden limits over the exclusion plan (upper-bound estimate).
  exclusion_rule_ids <- vapply(
    Filter(function(x) x$action %in% c("exclude_record", "exclude_conflict_group"), plan),
    function(x) x$rule_id,
    character(1)
  )
  total_rows <- as.numeric(audit$dataset_summary$rows[[1]] %||% NA_real_)
  planned_exclusions <- sum(vapply(
    Filter(function(x) x$rule_id %in% exclusion_rule_ids, plan),
    function(x) x$planned_excluded_records,
    numeric(1)
  ))
  total_pct <- if (is.finite(total_rows) && total_rows > 0) {
    100 * planned_exclusions / total_rows
  } else {
    NA_real_
  }
  burden <- policy$burden_limits
  if (is.finite(total_pct) && total_pct > as.numeric(burden$max_total_excluded_record_pct)) {
    add_human("BURDEN", sprintf(
      paste0(
        "Planned exclusions are %.2f%% of all rows (estimate), above the ",
        "policy limit of %s%%. Review the plan and approve or narrow it."
      ),
      total_pct, burden$max_total_excluded_record_pct
    ))
  }
  participant_burden <- estimate_participant_burden(
    issues[rule_id %in% exclusion_rule_ids],
    audit$interval_profile
  )
  if (!is.null(participant_burden)) {
    over <- participant_burden[
      is.finite(estimated_excluded_pct) &
        estimated_excluded_pct > as.numeric(burden$max_participant_excluded_record_pct)
    ]
    if (nrow(over)) {
      add_human("BURDEN", sprintf(
        paste0(
          "%d participant(s) would lose more than %s%% of their valid-time ",
          "records (estimate). Participant-level consequences require review."
        ),
        nrow(over), burden$max_participant_excluded_record_pct
      ), details = sprintf(
        # Identifiers stay out of the review packet, which people read, quote
        # and share; the per-participant estimates are in a separate file.
        paste0(
          "%d participant(s) over the limit; their estimated shares are in ",
          "cleaning_decision_participant_burden.csv (column ",
          "estimated_excluded_pct), which names participants and stays in ",
          "protected storage."
        ),
        nrow(over)
      ))
    }
  }

  # 5. Policy approval gate (gate condition 8).
  policy_approved <- identical(policy$policy$approval$status, "approved") &&
    nzchar(policy$policy$approval$approved_by %||% "")
  approval_downgrade <- isTRUE(enforcement$require_policy_approval) && !policy_approved

  # 6. Verdict.
  verdict <- if (length(blockers)) {
    "blocked"
  } else if (length(human_items)) {
    "human_review_required"
  } else if (!length(plan)) {
    "no_cleaning_required"
  } else if (approval_downgrade) {
    add_human("POLICY", paste0(
      "The decision policy (version ", policy$policy$version, ") has not been ",
      "signed by a designated reviewer. Set approval.status: approved with ",
      "approved_by and approved_utc after reviewing it; until then every ",
      "automatic verdict downgrades to human review."
    ))
    "human_review_required"
  } else {
    "auto_clean_approved"
  }

  list(
    decision = list(
      id = paste0("cleaning-decision-", format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")),
      generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      verdict = verdict,
      audit_run = list(
        run_id = audit$manifest$run_id %||% basename(audit$run_directory),
        run_directory = audit$run_directory,
        quality_status = as.character(audit$dataset_summary$quality_status[[1]] %||% "unknown"),
        rows = total_rows,
        valid_participants = as.integer(audit$dataset_summary$valid_participants[[1]] %||% NA_integer_),
        device_profile_id = as.character(audit$dataset_summary$device_profile_id[[1]] %||% "unknown"),
        device_verification_status = as.character(
          audit$dataset_summary$device_verification_status[[1]] %||% "unknown"
        ),
        input_checksums = as.list(audit$input_checksums)
      ),
      policy = list(
        id = policy$policy$id,
        version = policy$policy$version,
        path = policy$source_path,
        md5 = policy$source_md5,
        approval_status = policy$policy$approval$status,
        approved_by = policy$policy$approval$approved_by %||% ""
      ),
      versions = list(
        checklist = checklist_version,
        audit_runner = runner_version,
        decision_engine = "0.1.0"
      ),
      burden_estimate = list(
        planned_excluded_records = planned_exclusions,
        total_rows = total_rows,
        planned_excluded_record_pct = if (is.finite(total_pct)) round(total_pct, 4) else NA,
        estimation_note = paste0(
          "Upper-bound estimate; one record can match several rules. The ",
          "cleaning engine reconciles exact counts at apply time."
        )
      ),
      plan = plan,
      analysis_stage_review_items = review_items,
      human_review_items = human_items,
      blockers = as.list(blockers)
    ),
    participant_burden = participant_burden
  )
}

format_decision_markdown <- function(decision_bundle) {
  decision <- decision_bundle$decision
  lines <- c(
    "# Cleaning action decision",
    "",
    paste0("- Decision ID: `", decision$id, "`"),
    paste0("- Generated (UTC): ", decision$generated_utc),
    paste0("- Audit run: `", decision$audit_run$run_id, "`"),
    paste0("- Audit quality status: `", decision$audit_run$quality_status, "`"),
    paste0("- Policy: `", decision$policy$id, "` version ", decision$policy$version,
           " (approval: ", decision$policy$approval_status, ")"),
    "",
    paste0("## Verdict: `", decision$verdict, "`"),
    ""
  )
  verdict_text <- switch(
    decision$verdict,
    blocked = "The pipeline is blocked. Resolve the blockers below before any cleaning decision is possible.",
    human_review_required = paste0(
      "Automatic cleaning is NOT approved. A designated reviewer must review the items ",
      "below. To proceed after review, rerun the cleaning step with an explicit ",
      "--approved-by name; the approval is recorded in the cleaning manifest."
    ),
    auto_clean_approved = paste0(
      "Every modifying finding is inside the approved deterministic envelope ",
      "and below the burden limits. The cleaning engine may run without ",
      "per-run human intervention."
    ),
    no_cleaning_required = "No approved modifying action is needed for this dataset."
  )
  lines <- c(lines, verdict_text, "")
  if (length(decision$blockers)) {
    lines <- c(lines, "## Blockers", "")
    for (blocker in decision$blockers) lines <- c(lines, paste0("- ", blocker))
    lines <- c(lines, "")
  }
  if (length(decision$plan)) {
    lines <- c(
      lines,
      "## Deterministic plan",
      "",
      "| Rule | Action | Findings | Planned exclusions | % of rows | Catalog default |",
      "|---|---|---:|---:|---:|---|"
    )
    for (item in decision$plan) {
      lines <- c(lines, sprintf(
        "| %s | %s | %d | %s | %.3f | %s%s |",
        item$rule_id, item$action, item$finding_count,
        format(item$planned_excluded_records),
        item$affected_record_pct,
        item$catalog_default_action,
        if (isTRUE(item$matches_catalog_default)) "" else " (policy override)"
      ))
    }
    lines <- c(lines, "", sprintf(
      "Estimated total exclusions: %s of %s rows (%.2f%%).",
      format(decision$burden_estimate$planned_excluded_records),
      format(decision$burden_estimate$total_rows),
      as.numeric(decision$burden_estimate$planned_excluded_record_pct %||% NA_real_)
    ), "")
  }
  if (length(decision$human_review_items)) {
    lines <- c(lines, "## Items requiring human review", "")
    for (item in decision$human_review_items) {
      lines <- c(lines, paste0("- **", item$rule_id, "**: ", item$reason))
      for (detail in item$details %||% character()) {
        lines <- c(lines, paste0("  - ", detail))
      }
    }
    lines <- c(lines, "")
    if (!length(decision$plan)) {
      lines <- c(
        lines,
        paste0(
          "**Note:** no deterministic plan item is approvable under the ",
          "current policy, so a per-run approval would apply nothing. ",
          "Resolving the findings above requires a reviewed policy revision ",
          "(for example a changed per-rule limit) or upstream data ",
          "investigation."
        ),
        ""
      )
    }
  }
  if (length(decision$analysis_stage_review_items)) {
    lines <- c(lines, "## Analysis-stage review items (carried forward, not blocking)", "")
    for (item in decision$analysis_stage_review_items) {
      lines <- c(lines, sprintf(
        "- **%s** (%d finding(s), catalog action `%s`): %s",
        item$rule_id, item$finding_count, item$catalog_default_action, item$note
      ))
    }
    lines <- c(lines, "")
  }
  lines <- c(
    lines,
    "## Boundaries",
    "",
    paste0(
      "This decision classifies detected signatures against a human-approved ",
      "policy. It does not upgrade certainty, establish mechanism, or claim ",
      "that any flagged record is physiologically false. Raw inputs are never ",
      "modified; approved actions apply only to a new derived layer with a ",
      "complete per-record log."
    ),
    ""
  )
  paste(lines, collapse = "\n")
}

write_cleaning_decision <- function(decision_bundle, run_directory) {
  yaml_path <- file.path(run_directory, "cleaning_decision.yaml")
  md_path <- file.path(run_directory, "cleaning_decision.md")
  yaml::write_yaml(decision_bundle$decision, yaml_path)
  writeLines(format_decision_markdown(decision_bundle), md_path)
  if (!is.null(decision_bundle$participant_burden)) {
    data.table::fwrite(
      decision_bundle$participant_burden,
      file.path(run_directory, "cleaning_decision_participant_burden.csv")
    )
  }
  invisible(list(yaml = yaml_path, markdown = md_path))
}
