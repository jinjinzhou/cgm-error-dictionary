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
   - `input_path`: the data file relative to the intake (for example
     `cgm.parquet`), or a subfolder that holds only the data files. Never
     `.` or the project folder: it contains `results/`, whose Parquet
     outputs would be read as data on the next run.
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
   else (with your file-editing tool), and run
   `Rscript analysis/scripts/run_for_agent.R PROJECT_DIR profile`.
   If it stops on a missing column, say so (at level summaries it names the
   column; at level none ask the user to open the file it names) and go
   back to 2.
4. Explain the intake review field by field, as `run_for_agent.R` prints it
   (do not open `intake_review.generated.yaml` or
   `schema_inventory.generated.csv` yourself: they also hold counts observed
   in the file). Do not predict entry by
   entry which checks will run: the audit reports that itself, with the
   reason for each (step 3). Say only what follows from the intake, using
   "Limits to know" in `docs/RUN_ON_YOUR_DATA.md`: without a second clock,
   DUP-002 and DUP-003 do not run and DUP-001 and VALUE-001 compare one
   clock; COMPLETE-002 needs an `analysis_window` added to the profile by
   hand; `unknown` or a generic device skips the checks that depend on
   them; four entries are checked outside the audit and four have no code.
5. Ask the user to confirm the profile. Then continue with `cgm-audit`.

Never guess a time zone, a device or a unit, and never write an answer the
user has not confirmed.
