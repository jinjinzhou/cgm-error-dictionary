---
name: cgm-intake
description: Step 2 of the CGM workflow - describe the data file, draft analyst_intake.csv, generate the dataset profile and explain it field by field. Use after cgm-start, or when the user wants to fill in or fix the intake.
---

# Step 2 of 7: the intake

1. Run `Rscript analysis/scripts/describe_cgm_source.R PROJECT_DIR`.
   - At level `summaries` or `records` it prints the shape of each column.
   - At level `none` it prints only the file name. Say that you cannot see
     the description, and ask the user to open
     `PROJECT_DIR/source_description.yaml` and tell you, for each intake
     field, the column name they think fits. Remind them to paste only
     column names and shapes, not values.
2. Draft the answers of `PROJECT_DIR/analyst_intake.csv` (the `answer`
   column only), with a one-line reason for each, and show them to the user
   as a table. Use the column names and shapes, never values. Rules:
   - `timezone`, `timestamp_semantics`, `source_template` (the device) and
     `glucose_unit`: propose candidates and why (a trailing `Z` or an offset
     in the time shape means `offset_aware_instant`; percentiles between
     about 40 and 400 suggest mg/dL, between about 2 and 25 mmol/L), but the
     user chooses. `unknown` and `Generic / device not yet verified` are
     valid answers; explain what each costs (the checks that are skipped).
   - `system_time_column`: only a second device clock (for example Dexcom
     `systemTime`). If it is a counter that restarts, say that
     `system_time_anchors_bins: false` must be added under `time:` in the
     profile after it is generated.
   - `protected_output_confirmed`: only the user can say `yes`.
3. Write the answers the user confirmed into the `answer` column, nothing
   else, and run
   `Rscript analysis/scripts/generate_profile_from_intake.R PROJECT_DIR/analyst_intake.csv`.
   If it stops on a missing column, say which and go back to 2.
4. Explain `PROJECT_DIR/intake_review.generated.yaml` field by field (this
   file holds settings and column names, not data). Then sort the 34
   dictionary entries into: runs now, runs in part, needs a column the file
   lacks, checked outside the audit (ANALYSIS-001, ANALYSIS-002, PROV-003,
   PRIVACY-001), and no code yet (ID-002, SIGNAL-001 to SIGNAL-003). Use
   `analysis/config/cgm_quality_checklist.yaml` for required fields.
5. Ask the user to confirm the profile. Then continue with `cgm-audit`.

Never guess a time zone, a device or a unit, and never write an answer the
user has not confirmed.
