#!/usr/bin/env Rscript

# The agent configuration (docs/AGENT_WORKFLOW.md) is kept identical for
# Claude Code and Codex, names only scripts that exist, and the Claude Code
# hook blocks what it should.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
repo_root <- normalizePath(file.path(dirname(script_path), "..", ".."))
at <- function(...) file.path(repo_root, ...)
failures <- character()
check <- function(label, ok) {
  cat(sprintf("  [%s] %s\n", if (isTRUE(ok)) "ok" else "FAIL", label))
  if (!isTRUE(ok)) failures <<- c(failures, label)
}
same_file <- function(a, b) file.exists(a) && file.exists(b) &&
  identical(readLines(a, warn = FALSE), readLines(b, warn = FALSE))

check("CLAUDE.md and AGENTS.md are identical", same_file(at("CLAUDE.md"), at("AGENTS.md")))

claude_skills <- sort(basename(list.dirs(at(".claude", "skills"), recursive = FALSE)))
codex_skills <- sort(basename(list.dirs(at(".agents", "skills"), recursive = FALSE)))
check("the same skills for Claude Code and Codex", identical(claude_skills, codex_skills) && length(claude_skills) == 6L)
for (s in claude_skills) {
  check(paste0("skill ", s, " is identical in both"),
        same_file(at(".claude", "skills", s, "SKILL.md"), at(".agents", "skills", s, "SKILL.md")))
  text <- readLines(at(".claude", "skills", s, "SKILL.md"), warn = FALSE)
  check(paste0("skill ", s, " has a name and description"),
        identical(text[[1]], "---") && any(text == paste0("name: ", s)) && any(startsWith(text, "description: ")))
}

all_text <- unlist(lapply(c(at("CLAUDE.md"), at("docs", "AGENT_WORKFLOW.md"),
                            list.files(at(".claude", "skills"), "SKILL.md", recursive = TRUE, full.names = TRUE)),
                          readLines, warn = FALSE))
scripts <- unique(regmatches(all_text, regexpr("analysis/scripts/[A-Za-z0-9_]+\\.R", all_text)))
check("every script the instructions name exists", length(scripts) > 0 && all(file.exists(at(scripts))))

md <- readLines(at(".claude", "agents", "cgm-data-cleaner.md"), warn = FALSE)
md_body <- md[seq(which(startsWith(md, "You operate"))[[1]], length(md))]
toml <- paste(readLines(at(".codex", "agents", "cgm-data-cleaner.toml"), warn = FALSE), collapse = "\n")
toml_body <- sub("(?s).*developer_instructions = '''\n(.*?)'''.*", "\\1", toml, perl = TRUE)
check("the subagent instructions are identical for both tools",
      identical(sub("\n+$", "", paste(md_body, collapse = "\n")), sub("\n+$", "", toml_body)))
check("the subagent asks about ai_use and runs the pipeline through run_for_agent.R",
      grepl("ai_use: allowed", toml_body, fixed = TRUE) &&
        grepl("Rscript analysis/scripts/run_for_agent.R PROJECT_DIR audit", toml_body, fixed = TRUE))
check("the subagent gives no command that runs the pipeline scripts directly",
      !grepl("Rscript analysis/scripts/(audit_decide_clean|audit_cgm|decide_cleaning_action|run_cgm_cleaning|generate_profile_from_intake)\\.R",
             toml_body))
subagent_scripts <- unique(regmatches(toml_body, gregexpr("analysis/scripts/[A-Za-z0-9_]+\\.R", toml_body))[[1]])
check("every script the subagent names exists", all(file.exists(at(subagent_scripts))))

settings <- jsonlite::fromJSON(at(".claude", "settings.json"), simplifyVector = FALSE)
deny <- unlist(settings$permissions$deny)
check("settings deny reading Parquet and result files",
      all(c("Read(//**/*.parquet)", "Read(//**/results/**)", "Read(//**/review/**)") %in% deny))
check("settings deny editing agent_access.yaml", "Edit(//**/agent_access.yaml)" %in% deny)
hook_commands <- unlist(lapply(settings$hooks$PreToolUse, function(h) lapply(h$hooks, `[[`, "command")))
check("reading agent_logs/ with the Read tool is denied",
      "Read(//**/agent_logs/**)" %in% unlist(settings$permissions$deny))
check("the guard hook is registered for Bash",
      any(grepl("guard_agent_command.sh", hook_commands, fixed = TRUE)))

hook <- at(".claude", "hooks", "guard_agent_command.sh")
if (nzchar(Sys.which("sh"))) {
  status <- function(command, description = NULL) {
    json <- jsonlite::toJSON(list(tool_name = "Bash",
                                  tool_input = c(list(command = command), if (!is.null(description)) list(description = description))),
                             auto_unbox = TRUE)
    out <- suppressWarnings(system2("sh", shQuote(hook), input = json, stdout = FALSE, stderr = FALSE))
    as.integer(out)
  }
  check("hook blocks an approval", status("Rscript analysis/scripts/audit_decide_clean.R p.yaml --approved-by \"A B\"") == 2L)
  check("hook blocks running the audit directly", status("Rscript analysis/scripts/audit_decide_clean.R p.yaml") == 2L)
  check("hook allows the audit through run_for_agent.R", status("Rscript analysis/scripts/run_for_agent.R /p audit") == 0L)
  check("hook allows a project script given a Parquet path", status("Rscript analysis/scripts/describe_cgm_source.R /p --input /p/cgm.parquet") == 0L)
  check("hook blocks reading a result file", status("cat /p/results/run/quality_summary.csv") == 2L)
  check("hook blocks another project script given a Parquet path",
        status("Rscript analysis/scripts/profile_public_cgm_source.R /p/cgm.parquet /p/work x") == 2L)
  check("hook blocks another project script given a results folder",
        status("Rscript analysis/scripts/check_idempotence.R /p/results/a /p/results/b") == 2L)
  check("hook blocks running the preflight directly",
        status("Rscript analysis/scripts/preflight_cgm_quality_audit.R /p/dataset_profile.generated.yaml") == 2L)
  check("hook allows a project script that names no data",
        status("Rscript analysis/scripts/validate_cgm_configuration.R") == 0L)
  check("hook blocks a script chained with a read", status("Rscript analysis/scripts/summarize_run_for_agent.R /p && head /p/cgm.parquet") == 2L)
  check("hook blocks changing agent_access.yaml", status("sed -i s/none/records/ /p/agent_access.yaml") == 2L)
  check("hook allows ordinary commands", status("git status") == 0L)
  check("hook checks the command, not its description",
        status("Rscript analysis/scripts/describe_cgm_source.R /p --input /d/x.parquet",
               description = "Describe the source -> intake") == 0L &&
          status("ls", description = "list results/ and cgm.parquet") == 0L)
  check("hook still blocks a read whose description looks harmless",
        status("cat /p/results/run/quality_summary.csv", description = "show the summary") == 2L)
  check("hook allows reading the repository's cleaning policy",
        status("cat analysis/config/cleaning_decision_policy.yaml") == 0L)
  check("hook blocks a result file reached through analysis/config/..",
        status("cat analysis/config/../../p/results/run/cleaning_decision.md") == 2L)
  check("hook blocks a result file named next to a config file",
        status("cat analysis/config/cleaning_decision_policy.yaml /p/results/run/cleaning_decision.md") == 2L)
} else {
  cat("  (sh not found: hook checks skipped)\n")
}

if (length(failures)) {
  cat("\nFailed:\n", paste0("- ", failures, collapse = "\n"), "\n")
  quit(save = "no", status = 1L)
}
cat("\nAll agent configuration tests passed.\n")
