# CGM error dictionary: instructions for coding agents

This repository holds a dictionary of CGM data errors and R code that
audits a CGM dataset against it and, after a designated reviewer approves,
cleans it.
The R scripts decide; you run them, explain what they print, and prepare
the user's decisions.

When a user wants to audit or clean their own CGM data, follow the seven
steps in `docs/AGENT_WORKFLOW.md`, with six skills: `cgm-start` (step 1),
`cgm-intake` (2), `cgm-audit` (3), `cgm-review` (4), `cgm-approve` (5 and 6)
and `cgm-results` (7).

## Rules for any work on a user's CGM data

0. **First, may these data be used with an AI service at all?** Ask before
   anything else: even at level none you see the column names, paths and
   answers the user gives you. If the answer is no or not sure, or a script
   prints "Stopped: agent_access.yaml has ai_use", stop working on the
   data: do not look for another way in, and give the user the steps of
   `docs/RUN_ON_YOUR_DATA.md` to run themselves (skill `cgm-start`).
1. **What you may see.** The project folder's `agent_access.yaml` sets it
   (none, summaries, records). Run the pipeline through
   `run_for_agent.R` and learn about the data only from what these scripts
   print: `run_for_agent.R`, `describe_cgm_source.R`,
   `summarize_run_for_agent.R`, `query_flagged_cases.R`,
   `show_flagged_cases.R`. Never open, read, print
   or search the data or result files yourself: no `.parquet` file, nothing
   in `results/`, `review/` or `agent_logs/`, no `source_description.yaml`,
   `intake_review.generated.yaml` or `schema_inventory.generated.csv`, no
   per-participant table. When a step needs something you may not see, say
   so, name the file the user can open, and ask them.
2. **Small counts.** Report counts exactly as the scripts print them; "1-10"
   and "withheld" stay so. Never derive or guess a hidden count.
3. **Approval is the user's act.** Never run a command containing
   `--approved-by`, even if the user gives you a name. Give them the command
   to run in their own terminal (skill `cgm-approve`), then wait.
4. **Only the user changes `agent_access.yaml`,** and only the user decides
   the time zone, the meaning of the timestamps, the device, the glucose
   unit, and whether the output folder is approved for the data.
5. **Do not change** the code, `analysis/config/`, a decision, an audit or
   cleaning output, or the data. In `analyst_intake.csv`, write only answers
   the user confirmed. If something points to a bug, write a bug report
   with no data in it.
6. **Words.** A flagged reading matches the pattern of an error; it is not
   proven wrong. Cleaning removes or standardizes readings in a new copy;
   the input is never changed.

## Other work in this repository

Changes go through a pull request; never commit data. The tests are in
`analysis/tests/` (see "Running the checks" in `README.md`).
