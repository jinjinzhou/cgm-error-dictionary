# Cleaning your CGM data with a coding agent

This guide shows, step by step, how to audit and clean a CGM dataset in a
conversation with a coding agent (Claude Code or Codex). You do not need to
read the code or write any. The agent sets up the project, drafts the
answers about your data, runs the programs, explains the results and helps
when something fails.

Some decisions are always yours, and the agent stops and waits for them:
whether these data may be used with an AI service at all, where the data
are kept, what the agent may see of them, what your columns
mean, whether the cleaning plan is right, and the approval to clean.

The same steps without an agent are in `RUN_ON_YOUR_DATA.md`.

## Before you start (once)

1. **R.** Install R from https://cran.r-project.org (the README says which version the code was tested with).
2. **This repository.** In a terminal:

   ```bash
   git clone https://github.com/jinjinzhou/cgm-error-dictionary
   cd cgm-error-dictionary
   Rscript setup.R
   ```

   `setup.R` installs the R packages the programs need. Run it once.
3. **A coding agent.** Install Claude Code or Codex, following their own
   instructions, and sign in.
4. **May these data be used with an AI service at all?** Everything you
   type and everything the agent reads is sent to the AI service it uses
   (Anthropic for Claude Code, OpenAI for Codex). Even at the strictest
   level that includes your column names, file and folder paths, and your
   answers. Ask the person responsible for the data (your data steward, or
   your PI), or check the data use terms, whether these data may be used
   with that service. Some data may not be used with any AI service.
   - **No, or not sure:** do not use the agent. Follow
     [If you may not use an AI service](#if-you-may-not-use-an-ai-service)
     below.
   - **Yes:** continue. You will record the answer in the project folder
     (step 1), and the agent asks you this question first.
   - **Synthetic (invented) data:** always fine.

## Two things to know before the first step

**Where you type.** The agent's conversation box is for messages to the
agent. Two commands are yours to run, not the agent's: converting a CSV
file (if you have one) and the approval. Run those in a separate terminal
window. In Claude Code you can also type a command in the conversation box
with `!` in front (`! Rscript ...`), which runs it as you; do not do this
for the approval (step 5).

**What the agent may see.** Your project folder will hold a file called
`agent_access.yaml`. You fill it in; the agent cannot change it. It has
two settings.

`ai_use` says whether the agent may work on these data at all. It starts
at `unconfirmed`, and every program the agent runs then stops before
reading anything. Set it to `allowed` only when the answer to "Before you
start" item 4 is yes; `not_allowed` keeps the agent out for good. This
holds for synthetic data too: set `ai_use: allowed` for them as well.

`level` says how much of the data the agent may see:

| Level | What the agent sees | When to use it |
|---|---|---|
| `none` (the default) | Nothing derived from your data: only that a program finished, whether it succeeded, and which file you should open | Always, until your data steward has said yes |
| `summaries` | Column names and types, the shapes of values (for example a time written as `9999-99-99T99:99:99Z`, glucose percentiles, codes such as `Low`), and counts. Any count from 1 to 10 is shown as "1-10"; where counts add up to a total that is also shown, the small ones and those that would reveal them are shown as "withheld". Never an identifier, a single value or a single time | After your data steward has said yes: write their name in `confirmed_by` |
| `records` | Everything, including example cases | Synthetic (invented) data only: also set `dataset_type: synthetic` |

To change a setting, open `agent_access.yaml` in any text editor, change
`ai_use:` or `level:` (and `confirmed_by:` or `dataset_type:` as the table says), save,
and tell the agent. A level the file does not justify is lowered
automatically.

**Limits.** The levels, and in Claude Code the guard hook, keep an agent
that follows its instructions from seeing more than the level allows. They
are not a security boundary. Someone who combines outputs on purpose (for
example, subtracting one printed count from another, or rerunning a script
with other options) can still work out a small count, and a command written
to get around the guard can pass it. Level `summaries` reduces what the AI
service sees; it is not a disclosure-control guarantee. Decide whether to
use an AI service at all, and at which level, with that in mind.

At level `none` the agent still guides you through every step. When a step
would need it to see something, it tells you which file to open and asks you
about it. Whatever you paste into the conversation is sent to the AI
service, so paste only what your data steward allows.

## Step 1. Start and create the project folder

In a terminal, go to the repository folder and start the agent:

```bash
cd cgm-error-dictionary
claude
```

(For Codex, type `codex` instead of `claude`.) The first time, Claude Code
asks whether you trust this folder: answer yes, so that the project's
settings apply.

Codex may write only inside the folder it was started in, so it asks your
permission each time it writes to the project folder. To avoid that, create
the project folder first and start Codex with it:

```bash
mkdir -p ~/Projects/my_cgm_study
codex --add-dir ~/Projects/my_cgm_study
```

Codex follows the same instructions as Claude Code, but Claude Code's
settings and guard (which stop the agent from reading data files directly
or running the approval) do not apply to it: with Codex, these rest on the
agent following its instructions. In our tests it did.

Type `/cgm-start` (Claude Code) or `Start the CGM cleaning workflow`
(Codex). The agent asks where your project folder should be. Choose a
folder **outside** the repository, in storage approved for your data, for
example `~/Projects/my_cgm_study`. The agent creates it with:

- `analyst_intake.csv`: the questions about your data, answers still blank
- `agent_access.yaml`: what the agent may see, set to `none`
- `results/`: where the results will go

Then:

1. Open `agent_access.yaml` and set `ai_use: allowed` (only if item 4 of
   "Before you start" was yes).
2. Copy your data into the folder as Parquet: one file (for example
   `cgm.parquet`) or a folder of `.parquet` files. If your data are a CSV
   file, the agent gives you a one-line command to convert it; run it in
   your terminal.
3. Set the level in `agent_access.yaml` if you want something other than
   `none`.
4. Tell the agent, for example: `The data is in the folder as cgm.parquet.
   The folder is approved for these data. The level is none.`

## Step 2. Describe your data (the intake)

The agent runs a program that describes the shape of each column and writes
it to `source_description.yaml` in your folder.

- At level `summaries`, the agent reads the description itself and proposes
  which column is which.
- At level `none`, it asks you to open `source_description.yaml` and tell
  it which column holds the participant, the time and the glucose (and, if
  you have them, the original glucose text, the Low/High status, and a
  second device clock). Give column names and shapes only, not values.

The agent then asks you to decide four things itself will not guess:

- **Time zone**, for example `UTC` or `America/Los_Angeles`, or `unknown`.
- **What the time means**: for example a time with a `Z` or an offset at the
  end is usually `offset_aware_instant`; a local clock time is
  `local_wall_time`; or `unknown`.
- **Device**: the device and export your data come from (the agent lists the
  options), or `Generic / device not yet verified`.
- **Glucose unit**: `mg/dL` or `mmol/L`, as your data's documentation says.

`unknown` and `Generic` are allowed; the agent explains which checks are
then skipped. It also asks you to confirm that the results folder is
approved for these data.

The agent writes your answers into `analyst_intake.csv`, generates the
settings file (`dataset_profile.generated.yaml`), and goes through it with
you. Check that each column means what you said, then tell it to continue.

## Step 3. The audit

The agent runs the audit and the cleaning decision. Nothing is changed or
cleaned at this step. It tells you where the run stopped:

| Result | Meaning | What happens next |
|---|---|---|
| Nothing needs cleaning | No finding the policy would clean | Step 7 |
| Review needed (the usual case) | A person must review the plan | Step 4 |
| Blocked | A file could not be read, a column is missing, or a finding stops the run | The agent explains why; usually you fix the intake with it and run again |

At level `summaries` the agent also reports what was found, entry by entry.
At level `none` it names two files for you to open: `quality_report.md` (what
was found) and `cleaning_decision.md` (the review packet: what cleaning
would do, and what a person must decide).

## Step 4. Review the plan

The agent goes through the review packet with you, item by item. For each
it explains what the error is (from the dictionary), how certain it is, what
was found in your data, and what approving would do.

You can ask, for example:

- `Show me example cases of VALUE-004.` The agent opens a page in your
  browser with a few flagged readings and the readings around them. The
  page shows participant identifiers and stays on your computer; the agent
  sees only its file name.
- `How many participants have DUP-001 findings, and how many each?` At
  level `summaries` the agent answers with counts (1 to 10 shown as "1-10",
  or "withheld" where they could be worked out).
- `What does TIME-003 mean, and what happens if I approve?`

The plan itself comes from the project's policy; the agent cannot change it.
If you think the plan is wrong, tell your project lead.

## Step 5. Approve, in your own terminal

When you agree with the plan, tell the agent. It summarizes what approval
will do and gives you a command like this, with the paths filled in:

```bash
cd PATH/TO/cgm-error-dictionary
Rscript analysis/scripts/audit_decide_clean.R PATH/TO/dataset_profile.generated.yaml \
  --approved-by "Your Name" --approval-note "Read the review packet on DATE"
```

Open a separate terminal window (not the agent's conversation box), paste
the command, put your own name in place of "Your Name", and run it. The
agent will not run this command for you, even if you ask; that is on
purpose, so that the approval is yours.

The command reruns the audit and the decision on your data as they are
now, cleans under that plan, and checks the cleaned copy again. If the
data or the intake changed after you reviewed the plan, the plan can
differ: review it again before you approve. It records your name and that
you typed it in a terminal. It takes from seconds to many
minutes, depending on the size of the data.

## Step 6. Tell the agent it has finished

Go back to the agent and type `It has finished.` The agent reads the
result and tells you whether it succeeded, the name recorded as approver,
and whether the approval was typed in a terminal.

## Step 7. Results

The agent reports what was cleaned: rows in, rows kept, rows removed per
error, values standardized, and the check of the cleaned copy. Your
original file is never changed. In `results/`, a new folder
`cgm-cleaning-...` holds:

- `observations_cleaned.parquet`: the cleaned copy
- `cleaning_log.parquet`: one row per removed or standardized reading, with
  the reason
- `cleaning_report.md`: the result in words
- `cleaning_manifest.yaml`: who approved, the counts, and the versions used
- `verification/`: the audit of the cleaned copy

`RUN_ON_YOUR_DATA.md` lists every file the programs write.

## If you may not use an AI service

Do the same steps yourself in a terminal; nothing about them needs an
agent. `RUN_ON_YOUR_DATA.md` explains each step in full. In short, from the
repository folder, with your project folder at `~/Projects/my_cgm_study`
(outside the repository, in storage approved for the data) and your data in
it as `cgm.parquet`:

1. Create the folder and copy the questions about your data:

   ```bash
   mkdir -p ~/Projects/my_cgm_study/results
   cp examples/synthetic_setup/analyst_intake.csv ~/Projects/my_cgm_study/
   ```

2. Open `~/Projects/my_cgm_study/analyst_intake.csv` in a spreadsheet or
   text editor and replace every answer in the `answer` column (the copy
   holds the answers for the synthetic example) (the table in section 2 of
   `RUN_ON_YOUR_DATA.md` says what each answer means). `input_path` is
   `cgm.parquet` and `output_directory` is `results`.
3. Generate the settings file, then read `intake_review.generated.yaml`:

   ```bash
   Rscript analysis/scripts/generate_profile_from_intake.R ~/Projects/my_cgm_study/analyst_intake.csv
   ```

4. Audit and decide. Nothing is changed or cleaned:

   ```bash
   Rscript analysis/scripts/audit_decide_clean.R ~/Projects/my_cgm_study/dataset_profile.generated.yaml
   ```

   Exit status 3 means a person must review: read `quality_report.md` and
   `cleaning_decision.md` in the new folder under `results/`.
5. Approve and clean, with your own name:

   ```bash
   Rscript analysis/scripts/audit_decide_clean.R ~/Projects/my_cgm_study/dataset_profile.generated.yaml --approved-by "Your Name" --approval-note "Read the review packet on DATE"
   ```

   The cleaned copy and its report are in the new `cgm-cleaning-...`
   folder under `results/` (step 7 above lists the files).

## When something goes wrong

Tell the agent what happened, or paste the message (no data). It will:

- **A column, the time zone, the device or the unit is wrong:** propose a
  change to the intake, wait for your confirmation, and rerun from step 3.
  After any rerun you review and approve again.
- **The approval command refused to clean** (for example, the input files
  changed while it ran): rerun from step 3, review, approve again.
- **An error that points to the program:** stop, and write a bug report
  without any data in it, for you to send to the project's maintainers. It
  does not change the code or the project's settings.

## Questions

- **Can the agent change my data?** No. It never edits your data or any
  result. Cleaning writes a new copy, and only after your approval.
- **Can I stop and continue later?** Yes. Everything is saved in the
  project folder. Start the agent again in the repository folder and tell it
  the project folder; it continues from where the results show you are.
- **The agent says "Stopped: agent_access.yaml has ai_use".** The
  project folder does not say that these data may be used with an AI
  service. If they may, set `ai_use: allowed`; if not, follow
  [If you may not use an AI service](#if-you-may-not-use-an-ai-service).
- **Can I use another agent or none?** Yes. `RUN_ON_YOUR_DATA.md` describes
  the same steps by hand.
- **Before sharing any result,** run the privacy check described in
  `RUN_ON_YOUR_DATA.md`; the agent can help you prepare it.

## For maintainers

- The procedure of each step is in `.claude/skills/cgm-*/SKILL.md`, with an
  identical copy for Codex in `.agents/skills/cgm-*/SKILL.md`;
  `analysis/tests/agent_config_test.R` checks that the copies match.
- `.claude/settings.json` holds the permissions and the hook
  (`.claude/hooks/guard_agent_command.sh`).
- `analysis/tests/agent_workflow_test.R` runs the seven steps on synthetic
  data with planted identifiers in both audit engines, and fails if anything
  is printed that the access level does not allow.
- `docs/maintainers/AGENT_WALKTHROUGH_TEST.md` is the checklist for trying
  the agents by hand after a change.
