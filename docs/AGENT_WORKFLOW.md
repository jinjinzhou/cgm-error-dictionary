# Cleaning with a coding agent

This guide is for running the audit and cleaning of `RUN_ON_YOUR_DATA.md`
in a conversation with a coding agent, Claude Code or Codex. The agent sets
up the project, drafts the intake, runs the scripts, explains the results
and helps when something fails. Two things stay with you: what the agent may
see of your data, and the approval to clean.

## Start

Open the repository folder in Claude Code or Codex and type `/cgm-start`
(Claude Code) or "start the CGM cleaning workflow" (Codex). The agent then
goes through seven steps, and stops where you need to decide:

| Step | The agent | You |
|---|---|---|
| 1. Project folder | Creates it outside the repository (`init_cgm_project.R`) and explains where the data go | Put the data there as Parquet; confirm the folder is approved for the data; set the access level (below) |
| 2. Intake | Describes the columns (`describe_cgm_source.R`), drafts `analyst_intake.csv`, generates the profile (`run_for_agent.R PROJECT_DIR profile`) and explains it | Confirm each answer; choose the time zone, the meaning of the timestamps and the device yourself |
| 3. Audit | Runs `run_for_agent.R PROJECT_DIR audit`, which runs `audit_decide_clean.R` without approval, keeps its console output in a log for you, and prints a summary that follows the access level | |
| 4. Review | Goes through the review packet item by item; shows example cases on your screen (`show_flagged_cases.R`); answers questions with counts (`query_flagged_cases.R`) | Decide whether the plan is right |
| 5. Approval | Gives you the approval command and waits | Run it in your own terminal, with your name |
| 6. Check | Reads what the command did | |
| 7. Results | Reports the cleaning, explains any failure, fixes the intake with you and reruns | Confirm any change |

## What the agent may see

Everything the agent reads, and everything a command prints, is sent to the
AI service. The project folder holds `agent_access.yaml`, which sets what the
scripts print for the agent:

| Level | What the agent sees | When |
|---|---|---|
| `none` (the default) | Nothing derived from the data: only that a script finished, its exit status, and which file you should open | Until the data steward has confirmed that summaries of these data may be shown to the AI service you use |
| `summaries` | Column names and types, the shapes of values (a time written as `9999-99-99T99:99:99Z`, glucose percentiles, codes such as `Low`), and counts; any count from 1 to 10 is shown as "1-10"; never an identifier, a single value or a single time | After that confirmation: write the name of the person who confirmed it in `confirmed_by` |
| `records` | Everything, including example cases | Synthetic data only (`dataset_type: synthetic`) |

A level the file does not justify is lowered: `summaries` without
`confirmed_by` becomes `none`, and `records` on real data becomes `summaries`
or `none`. Only you change the file; the Claude Code settings stop the agent
from editing it.

At level `none`, the agent says when a step would need it to see something,
tells you which file to open, and asks you about it instead. Whatever you
paste into the conversation is sent to the AI service, so paste only what
the data steward allows.

The scripts never print what the agent may not see. The pipeline's own
scripts report counts on the console, so the agent runs them through
`run_for_agent.R`, which keeps that output in `agent_logs/` for you. The settings and
instructions add further barriers (the agent may not read Parquet files or
the per-participant tables), but an agent with a shell could still run a
command that prints data. In Claude Code, every command outside the
project's scripts needs your permission; read what it does before you allow
it.

## Approval

The approval is always yours, in your own terminal:

```bash
cd PATH/TO/cgm-error-dictionary
Rscript analysis/scripts/audit_decide_clean.R PATH/TO/dataset_profile.generated.yaml \
  --approved-by "Your Name" --approval-note "Read the review packet on DATE"
```

Run it in a separate terminal window, not in the agent's conversation box:
text typed there is a message to the agent, which will not run it.
The agent prepares this command with the paths filled in and tells you what
it will do. It does not run it: in Claude Code, a hook blocks any command the
agent runs that contains `--approved-by`. The command reruns the audit,
checks that the findings match the decision you reviewed, cleans, and
re-audits the cleaned copy. `pipeline_summary.yaml` records your name and
whether the command was typed in a terminal (`approval_from_terminal`), so a
reader can tell an approval you typed from one run by a program. Then go
back to the agent and say that it has finished.

## When something fails

The agent reads the exit status and the message:

- An intake or profile problem (a column, the time zone, the device): the
  agent proposes the change, you confirm, it edits the intake, regenerates
  the profile, and reruns from step 3.
- The cleaning step refused (the input changed, or a count no longer matches
  the decision): rerun from step 3, review again, approve again.
- Exit 5, or anything that points to the code: the agent stops and writes a
  bug report (commands, versions, messages; no data). It does not change the
  code, the configuration in `analysis/config/`, or any result file.

## For maintainers

- The procedure of each step is in `.claude/skills/cgm-*/SKILL.md`, with an
  identical copy for Codex in `.agents/skills/cgm-*/SKILL.md`;
  `analysis/tests/agent_config_test.R` checks that the copies match.
- `.claude/settings.json` holds the permissions and the hook
  (`.claude/hooks/guard_agent_command.sh`).
- `analysis/tests/agent_workflow_test.R` runs the seven steps on synthetic
  data with planted identifiers in both audit engines, and fails if anything
  is printed that the access level does not allow.
- `docs/AGENT_WALKTHROUGH_TEST.md` is the checklist for trying the workflow
  by hand in Claude Code and Codex.
