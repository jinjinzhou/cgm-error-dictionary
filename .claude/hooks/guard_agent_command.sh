#!/bin/sh
# PreToolUse hook for the Bash tool (registered in .claude/settings.json).
# Claude Code passes the tool call as JSON on standard input. Exit 2 blocks
# the command and shows the message to the agent. See docs/AGENT_WORKFLOW.md.
#
# 1. Approval is the user's act: any command containing --approved-by is
#    blocked; the agent gives the command to the user to run in a terminal.
# 2. Only the user changes agent_access.yaml.
# 3. Data and result files are read only through the six agent scripts
#    (init_cgm_project.R, describe_cgm_source.R, run_for_agent.R,
#    summarize_run_for_agent.R, query_flagged_cases.R, show_flagged_cases.R),
#    which print what the access level allows. A command that names such
#    files any other way, other project scripts included, is blocked.
# This is a barrier for an agent that follows its instructions, not a
# security boundary: see the limits in docs/AGENT_WORKFLOW.md.

input=$(cat)

block() {
  printf '%s\n' "$1" >&2
  exit 2
}

case "$input" in
  *--approved-by*)
    block "Blocked: approval is the user's act. Do not run commands containing --approved-by. Give the user the full command to run in their own terminal, then wait (skill cgm-approve)." ;;
esac

# The pipeline scripts print counts on the console whatever the access level;
# the agent runs them through run_for_agent.R, which keeps that output in a log.
if printf '%s' "$input" | grep -Eq 'analysis/scripts/(audit_decide_clean|generate_profile_from_intake|audit_cgm|run_cgm_quality_audit[A-Za-z_]*|preflight_cgm_quality_audit|decide_cleaning_action|run_cgm_cleaning)\.R'; then
  block "Blocked: run the pipeline through run_for_agent.R (Rscript analysis/scripts/run_for_agent.R PROJECT_DIR profile|audit), which keeps the console output in a log for the user. Approval is the user's, in their own terminal."
fi

if printf '%s' "$input" | grep -q 'agent_access\.yaml' &&
   printf '%s' "$input" | grep -Eq '(>|sed |tee |cp |mv |rm |perl |python|Rscript -e|write|truncate|ed )'; then
  block "Blocked: only the user changes agent_access.yaml. Ask them to edit it."
fi

# A single call of one of the six agent scripts, with nothing chained after it.
pure_script=0
if printf '%s' "$input" | grep -Eq '"command"[[:space:]]*:[[:space:]]*"Rscript analysis/scripts/(init_cgm_project|describe_cgm_source|run_for_agent|summarize_run_for_agent|query_flagged_cases|show_flagged_cases)\.R[^"]*"' &&
   ! printf '%s' "$input" | grep -Eq '(&&|;|\|\||\||`|\$\(|>)'; then
  pure_script=1
fi
# The repository's own configuration (analysis/config/cleaning_decision_policy.yaml,
# say) holds no data; its names are removed before matching the result names.
# Only plain file names are removed, so a path that climbs out of
# analysis/config/ with .. is still matched.
scrubbed=$(printf '%s' "$input" | sed -E 's#analysis/config/([A-Za-z0-9_-]+/)?[A-Za-z0-9_-]+\.(yaml|yml|json|csv|md)##g')
if [ "$pure_script" -eq 0 ] &&
   printf '%s' "$scrubbed" | grep -Eq '\.parquet|results/|review/cases_|source_description\.yaml|participant_burden|cleaning_decision|quality_issues|quality_summary|quality_report|cleaning_report|cleaning_manifest|pipeline_summary|cleaning_log|intake_review|schema_inventory|agent_logs'; then
  block "Blocked: data and result files are read only through the project scripts (summarize_run_for_agent.R, query_flagged_cases.R, show_flagged_cases.R, describe_cgm_source.R), which print what agent_access.yaml allows."
fi
exit 0
