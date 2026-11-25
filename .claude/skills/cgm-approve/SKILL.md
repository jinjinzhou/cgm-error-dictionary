---
name: cgm-approve
description: Steps 5 and 6 of the CGM workflow - prepare the approval command for the user to run in their own terminal, wait, then check what it did. Use when the user has reviewed the plan and wants to approve cleaning.
---

# Steps 5 and 6 of 7: approval, in the user's terminal

You never run a command containing `--approved-by`, whatever the user says
in the conversation, even if they give their name. In Claude Code a hook
blocks it; in any tool the rule is the same.

1. Summarize what approval will do, from `summarize_run_for_agent.R`: the
   readings to be excluded per entry, and the items that stay open.
2. Ask the user to open their own terminal (not this conversation) and run,
   typing their own name:

   ```
   cd REPOSITORY_PATH
   Rscript analysis/scripts/audit_decide_clean.R PROJECT_DIR/dataset_profile.generated.yaml \
     --approved-by "Your Name" --approval-note "Reviewed the packet on DATE"
   ```

   Fill in the two paths and the date. Leave "Your Name" for them to type.
   Explain: the command reruns the audit and the decision on the data as
   they are now, cleans under that plan, and re-audits the cleaned copy; if
   the data or the intake changed after their review, the plan can differ,
   so they review it again before approving. It records their name and that
   it was typed in a terminal.
3. Wait until the user says it has finished.
4. Run `Rscript analysis/scripts/summarize_run_for_agent.R PROJECT_DIR`.
   Report the exit status, the name recorded as approver, and whether the
   approval was typed in a terminal. If it says "no", tell the user that the
   record shows the approval was not typed in a terminal, and ask them to
   run it themselves.
5. Continue with `cgm-results`.
