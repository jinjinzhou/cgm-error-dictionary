---
name: cgm-start
description: Start the agent-guided CGM audit and cleaning workflow (step 1 of 7). Use when the user wants to audit or clean their own CGM data, types /cgm-start, or asks how to begin.
---

# Step 1 of 7: the project folder

Read `docs/AGENT_WORKFLOW.md` once if you have not. The rules in `CLAUDE.md`
(or `AGENTS.md`) apply to every step; the most important: you never read
the data or result files yourself, you work only from what the project
scripts print, and you never run a command containing `--approved-by`.

1. Tell the user, in two or three sentences, what will happen: seven steps,
   where they decide, and that approval happens in their own terminal.
2. Check R: run `Rscript --version`. If R or packages are missing, give the
   user `Rscript setup.R` to run (it installs into their user library).
3. Ask where the project folder should be. It must be outside this
   repository, in storage approved for the data. Then run
   `Rscript analysis/scripts/init_cgm_project.R PROJECT_DIR`
   and relay its "Next" list.
4. Explain `agent_access.yaml` (the table in `docs/AGENT_WORKFLOW.md`):
   it starts at `none`; the user, not you, may raise it, and `summaries`
   needs the name of whoever confirmed that summaries of these data may be
   shown to this AI service; `records` is for synthetic data only. Tell them
   once that whatever they paste into the conversation is sent to the AI
   service.
5. Ask the user to put the data in the folder (Parquet; for a CSV give the
   conversion line the script printed) and to tell you when it is there and
   which level they set. Do not continue until they confirm that the folder
   is approved for the data.
6. Continue with the `cgm-intake` skill.

Stop points: the folder location, the storage confirmation, the access
level. Do not choose any of them for the user.
