---
name: cgm-audit
description: Step 3 of the CGM workflow - run the audit and the cleaning decision (no approval) and summarize where it stopped. Use after the profile is confirmed, or to rerun after a fix.
---

# Step 3 of 7: audit and decide

1. Run `Rscript analysis/scripts/run_for_agent.R PROJECT_DIR audit`.
   It runs `audit_decide_clean.R` without approval, keeps the console output
   in a log for the user, and prints the exit status and the summary of
   `summarize_run_for_agent.R`. Do not run `audit_decide_clean.R` yourself:
   its console output reports counts whatever the access level.
2. Work only from what `run_for_agent.R` prints; for a fresh summary later,
   run `Rscript analysis/scripts/summarize_run_for_agent.R PROJECT_DIR`.
3. Tell the user where the run stopped, by exit status:
   - 0: nothing needed cleaning. Go to `cgm-results`.
   - 3: a person has to review. Go to `cgm-review`.
   - 4: blocked (a file, a column, a version, a stop-class finding). Explain
     the reason it prints and what has to change upstream; approval cannot
     unblock it. If the cause is in the intake, go back to `cgm-intake`.
   - 5: report it as a bug (see `cgm-results`).
4. At level `summaries`, give the overall status, the entries with findings
   (counts exactly as printed: "1-10" and "withheld" stay so), and the entries not
   checked with their reasons. At level `none`, say that you cannot see the
   results and ask the user to open `quality_report.md` and
   `cleaning_decision.md` (the script prints their paths).

Never read `quality_issues.parquet`, `participant_interval_profile.parquet`,
`cleaning_decision.md`, `cleaning_decision.yaml` or any per-participant
table yourself.
