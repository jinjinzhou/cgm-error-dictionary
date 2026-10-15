---
name: cgm-review
description: Step 4 of the CGM workflow - walk the user through the review items of the cleaning decision, show example flagged cases on their screen, and answer questions with counts. Use when the audit stopped for human review (exit 3) or the user asks about a finding.
---

# Step 4 of 7: review

1. From `summarize_run_for_agent.R`, list the plan (entries and readings to
   exclude) and the items for a person to decide.
2. For each item, in this order: the entry's plain sentence, quoted from
   `docs/error_dictionary/error_dictionary_entries.json`
   (`entries[RULE].plain`); its certainty and default action from
   `analysis/config/cgm_quality_checklist.yaml`; what this dataset showed
   (counts as printed); what approving would do to it. For a probable or
   possible entry, say that its default action is review or a sensitivity
   analysis, not removal.
3. To let the user see cases, run
   `Rscript analysis/scripts/show_flagged_cases.R PROJECT_DIR --rule RULE --n 5`
   It writes a page in `PROJECT_DIR/review/` and opens it in their browser.
   You see only the path. Ask the user what they see; do not ask them to
   paste the table. Never open or read the page yourself.
4. For questions about how findings are spread (how many participants, how
   many per participant, hour of day, recorded values), run
   `Rscript analysis/scripts/query_flagged_cases.R PROJECT_DIR --rule RULE`
   (or without `--rule` for all entries). At level `none` it prints no
   counts: tell the user and offer the cases page instead.
5. The decision itself is not yours. You may not change the plan, the
   policy or any result file. If the user wants a different plan, explain
   that the policy (`analysis/config/cleaning_decision_policy.yaml`) decides
   it and that changing the policy is a reviewed change for the project
   lead, not part of this run.
6. When the user says the plan is right, continue with `cgm-approve`.
