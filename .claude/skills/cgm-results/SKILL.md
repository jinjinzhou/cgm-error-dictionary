---
name: cgm-results
description: Step 7 of the CGM workflow - report the cleaning result, explain any failure, fix the intake with the user and rerun, or write a bug report. Use after the approval command has run, or whenever a CGM pipeline run fails.
---

# Step 7 of 7: results and problems

1. Run `Rscript analysis/scripts/summarize_run_for_agent.R PROJECT_DIR`.
2. If the exit status is 0, report: rows in, retained, excluded and
   standardized, the readings excluded per entry, the re-audit status, and
   the items still open for the analysis stage. Name the files the user now
   has (`docs/RUN_ON_YOUR_DATA.md`, step 9): `observations_cleaned.parquet`,
   `cleaning_log.parquet`, `cleaning_report.md`, `cleaning_manifest.yaml`,
   `verification/`. Raw input was not changed.
3. If it failed, by exit status and message:
   - 3 after approval, "approved but nothing could be applied": every
     planned finding failed a policy limit; explain the limit from the
     review packet summary; changing the policy is for the project lead.
   - 4 with an intake cause (column, time zone, device, unit): propose the
     change, get the user's confirmation, edit only the `answer` column of
     `analyst_intake.csv`, regenerate the profile
     (`run_for_agent.R PROJECT_DIR profile`), and rerun from `cgm-audit`.
   - 4 because the cleaning step refused (input changed, a count drifted, a
     participant over the burden limit): rerun from `cgm-audit`, review
     again, approve again in the terminal.
   - 5, or anything that points to the code: stop. Write a bug report with
     the commands run, the exit statuses, `R --version`, the repository
     commit (`git log -1 --format=%H`) and the error messages, with no data,
     no participant, no value. Do not change code, `analysis/config/`, or
     any result file.
4. Offer the checks that run outside the audit when they apply
   (`docs/RUN_ON_YOUR_DATA.md`, step 6): PROV-003 before reporting numbers,
   ANALYSIS-004 when comparing raw and cleaned metrics, and the privacy
   check (step 7) before sharing any file.
