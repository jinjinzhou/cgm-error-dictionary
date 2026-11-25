---
name: cgm-start
description: Start the agent-guided CGM audit and cleaning workflow (step 1 of 7). Use when the user wants to audit or clean their own CGM data, types /cgm-start, or asks how to begin.
---

# Step 1 of 7: the project folder

Read `docs/AGENT_WORKFLOW.md` once if you have not. The rules in `CLAUDE.md`
(or `AGENTS.md`) apply to every step; the most important: you never read
the data or result files yourself, you work only from what the project
scripts print, and you never run a command containing `--approved-by`.

1. Before anything else, ask: may these data be used with this AI service?
   Explain in one or two sentences that even at the strictest level the
   service sees the column names, file and folder paths, and the answers
   they give; that the data steward or the data use terms decide; and that
   synthetic data are always fine, though `ai_use: allowed` must still be set.
   - **No, or not sure:** do not create a project or run any script on the
     data. Say that the same steps run without an agent, and give them the
     commands of `docs/RUN_ON_YOUR_DATA.md` sections 1 to 5, with their
     paths filled in: copy the intake template and fill in the answers,
     `generate_profile_from_intake.R`, `audit_decide_clean.R` without
     approval, read `cleaning_decision.md`, then `audit_decide_clean.R`
     with `--approved-by` in their terminal. You may explain any of these
     in general terms, but do not ask about or look at their data. Stop.
   - **Yes:** continue. In step 4 they set `ai_use: allowed` in
     `agent_access.yaml` themselves; until then every project script stops
     (exit status 6) before reading anything.
   Then tell the user, in two or three sentences, what will happen: seven
   steps, where they decide, and that approval happens in their own
   terminal.
2. Check R: run `Rscript --version`. If R or packages are missing, give the
   user `Rscript setup.R` to run (it installs into their user library).
3. Ask where the project folder should be. It must be outside this
   repository, in storage approved for the data. Then run
   `Rscript analysis/scripts/init_cgm_project.R PROJECT_DIR`
   and relay its "Next" list.
4. Explain `agent_access.yaml` (the table in `docs/AGENT_WORKFLOW.md`):
   `ai_use` starts at `unconfirmed`, and the user sets it to `allowed`
   (for synthetic data too); `level` starts at
   `none`; the user, not you, may raise it, and `summaries`
   needs the name of whoever confirmed that summaries of these data may be
   shown to this AI service; `records` is for synthetic data only. Tell them
   once that whatever they paste into the conversation is sent to the AI
   service.
5. Ask the user to put the data in the folder (Parquet; for a CSV give the
   conversion line the script printed) and to tell you when it is there and
   which level they set. Do not continue until they confirm that the folder
   is approved for the data.
6. Continue with the `cgm-intake` skill.

If any script prints "Stopped: agent_access.yaml has ai_use", ask the user
whether these data may be used with this AI service, and go back to 1.

Stop points: whether AI may be used with the data, the folder location, the storage confirmation, the access
level. Do not choose any of them for the user.
