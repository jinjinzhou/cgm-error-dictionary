# CGM Error Dictionary

A catalog of the ways real-world continuous glucose monitoring (CGM) data go
wrong, with a reference implementation that detects them. Each of the 34
entries gives a plain definition, a detection signature with its parameters, a
default action, a reference detector, and the published sources behind it;
12 entries also have a small worked example. Pick up one entry and drop it
into your own pipeline, or run the whole audit on a Parquet file.

Open `docs/error_dictionary/cgm_error_dictionary.html` in a browser to read the
dictionary.

## How the repository fits together

Three parts: **the dictionary** (what can go wrong in CGM data), **the
pipeline** (code that checks a dataset against the dictionary and, with a
designated reviewer's approval, cleans a copy), and **the evidence** (tests, examples, and the
scripts behind the paper).

```text
 analysis/config/          the rules: the dictionary (cgm_quality_checklist.yaml),
   (YAML)                   the cleaning policy, device profiles, settings
        │ read by
        ▼
 analysis/scripts/         programs you run ──uses──► analysis/R/  (function libraries)
        │
        │  INTAKE    generate_profile_from_intake.R   intake answers -> dataset profile
        │  AUDIT     audit_cgm.R                      reports on all 34 entries, checking those
        │                                             it can; never changes data
        │  DECIDE    decide_cleaning_action.R         what may be cleaned; writes the review packet
        │  APPROVE   a person adds --approved-by "Name"
        │  CLEAN     run_cgm_cleaning.R               a cleaned copy and a log of changed records
        │  RE-AUDIT  audit_cgm.R on the cleaned copy
        │  audit_decide_clean.R runs AUDIT to RE-AUDIT, stopping where a person must decide
        ▼
 your project folder,      results/: reports, review packet, cleaned copy
   outside the repository   (your data is never changed)

 analysis/tests/ and examples/   prove the above agree; docs/error_dictionary/ is
                                 the dictionary as a web page, built from config/
```

Only eight entries can change data, and only after a designated reviewer
approves: six
remove records (TIME-001, VALUE-002, DUP-001, VALUE-001, VALUE-004, ID-001)
and two standardize values (FILE-003, VALUE-003). Every other entry is
reported, never applied.

| You want to | Run | Read first |
|---|---|---|
| Check and clean your own data | `generate_profile_from_intake.R`, then `audit_decide_clean.R` | `docs/RUN_ON_YOUR_DATA.md` |
| Only check, never clean | `audit_cgm.R` | the same guide, step 4 (the guide numbers its own steps) |
| Check that a rerun gives the same result | `check_idempotence.R` | the same guide, step 6 |
| Check files before sharing them | `preflight_release_privacy.R` | the same guide, step 7 |
| Check and clean your data in a conversation with a coding agent | `claude`, then `/cgm-start` (Claude Code); or `codex`, then ask it to start the CGM cleaning workflow | `docs/AGENT_WORKFLOW.md` |
| Check that the code works, on synthetic data | `examples/synthetic_setup/run_all.R` and the tests in `analysis/tests/` | `examples/synthetic_setup/README.md` |
| Read the dictionary | open `docs/error_dictionary/cgm_error_dictionary.html` | |
| Know what a file does | | `analysis/scripts/README.md`, `analysis/R/README.md` |

Files are named by what they do, not by step, and follow a common layout for
R projects: functions in `R/`, programs in `scripts/`, settings in `config/`,
tests in `tests/`.
`examples/synthetic_setup/02_generate_profile_from_intake.R` only runs
`analysis/scripts/generate_profile_from_intake.R` on the example's intake.

## No data in this repository

This repository holds the dictionary, code, and synthetic test data only.
Never commit participant-level data, real dataset outputs, credentials, or
local paths to protected storage. The `.gitignore` blocks Parquet, RDS, Excel,
and SAS files and all `results/` folders; the only tracked Parquet file is the
synthetic example.

## Quick start

Tested with R 4.5 and 4.6.

```bash
Rscript setup.R
Rscript examples/synthetic_setup/run_all.R
```

`setup.R` installs any missing R packages into your user library. `run_all.R`
builds a small synthetic dataset with known errors, generates a dataset profile
from plain-language answers, runs the audit, and checks that every expected
finding was found. Then read `examples/synthetic_setup/README.md`.

To audit your own data, fill in a copy of
`examples/synthetic_setup/analyst_intake.csv`, generate a profile with
`analysis/scripts/generate_profile_from_intake.R`, review it, and run
`analysis/scripts/audit_decide_clean.R` on it. The audit never modifies its
input. `docs/RUN_ON_YOUR_DATA.md` walks through every step;
`docs/AGENT_WORKFLOW.md` does the same with a coding agent, first asking
whether your data may be used with an AI service at all.

## Layout

| Path | What it holds |
|---|---|
| `analysis/config/cgm_quality_checklist.yaml` | The governed rule catalog: identifiers, signatures, parameters, actions, certainty, severity (provisional), status |
| `analysis/config/rule_verification.yaml` | Which test verifies each rule, and what it does not show |
| `analysis/config/rule_evidence_basis.yaml` | The external evidence behind each rule |
| `analysis/config/evidence_registry.yaml` | The published sources the dictionary cites |
| `analysis/scripts/error_dictionary_entries.py` | Plain definitions, reference detectors, examples, and model-training notes |
| `analysis/scripts/render_error_dictionary.py` | Builds the HTML dictionary and its JSON export |
| `analysis/scripts/` | All command-line programs, grouped by purpose in its README; the main program is `audit_decide_clean.R` |
| `analysis/R/` | The audit, cleaning-decision, and cleaning engine (see its README) |
| `analysis/tests/` | Tests on synthetic and deterministic data |
| `analysis/tool_audit/` | Synthetic test files and scripts for testing other CGM tools |
| `docs/RUN_ON_YOUR_DATA.md` | How to run the audit and cleaning on your own data, and what each output file is |
| `docs/error_dictionary/` | The dictionary as a web page and a JSON export, built from `analysis/config/` (do not edit by hand) |
| `docs/AGENT_WORKFLOW.md` | How to audit and clean your data with a coding agent, and the same steps without one |
| `CLAUDE.md`, `AGENTS.md` | Instructions a coding agent reads in this repository (the two files are identical) |
| `.claude/skills/`, `.agents/skills/` | The steps of the agent workflow, for Claude Code and for Codex (identical copies) |
| `.claude/settings.json`, `.claude/hooks/` | What Claude Code may run and read here; a guard that blocks the approval, and reads of data except through the six agent scripts |
| `.claude/agents/`, `.codex/agents/` | The optional assistant described in the paper |
| `examples/synthetic_setup/` | End-to-end example on synthetic data |
| `examples/agent_walkthrough/` | Synthetic data for trying the agent workflow by hand |
| `docs/maintainers/` | A checklist for trying the agent workflow by hand in Claude Code and Codex |

## Scripts behind the paper's analyses

These scripts produced the paper's results. They run on data that this
repository does not distribute: AI-READI under its data use agreement, and the
public datasets from their distributors. The conversion and sensitivity
scripts write participant-level intermediate files; write them to protected
storage outside this repository (the `.gitignore` blocks Parquet files and
`results/` folders). Only aggregate tables are reported in the paper.

| Paper | Script |
|---|---|
| Supplement section 4: AI-READI conversion | `analysis/scripts/convert_aireadi_to_parquet.R` |
| Supplement section 4: test with injected errors | `analysis/scripts/run_aireadi_benchmark.R` |
| Supplement section 4: isolated Low and High readings (VALUE-005), COMPLETE-003 | `analysis/scripts/run_aireadi_priority_sensitivities.R` |
| Section 5: public datasets (Table 1, Tables S4 and S5) | `analysis/scripts/profile_public_cgm_source.R`, `convert_public_cgm_datasets.R`, `run_reference_detectors_public.R`, `summarize_public_audit.py` |
| Section 6: dropping Low and High readings (AI-READI) | `analysis/scripts/run_censor_mapping_sensitivity.R`, then `summarize_censored_handling_prespec.R` |
| Figure S2 | `analysis/scripts/draw_figure_s2_clock_conflict_example.R` (invented readings) |
| Section 2: optional assistant | `.claude/agents/cgm-data-cleaner.md` (Claude Code), `.codex/agents/cgm-data-cleaner.toml` (Codex) |

The VHA analyses ran inside the VA computing environment and are not included,
nor is Figure 3, which combines AI-READI with VA results.
The VHA part of section 6 derived the metrics without Low and High readings
from per-patient counts; that derivation is `analysis/R/censored_handling_prespec.R`,
tested on invented readings by `analysis/tests/censored_handling_prespec_test.R`.

Run order: a script listed later needs the output of an earlier one, except
where noted.

1. Public datasets: `profile_public_cgm_source.R` (one dataset at a time,
   aggregate counts only; it informed the row selection written into the
   converter and is not read by later scripts), then
   `convert_public_cgm_datasets.R` (writes Parquet and a `dataset_profile.yaml`
   per dataset), then, in either order, `audit_cgm.R` on each
   `dataset_profile.yaml` and `run_reference_detectors_public.R` (both read
   only the converter's output), then `summarize_public_audit.py` (reads both).
2. AI-READI: `convert_aireadi_to_parquet.R`, then `run_aireadi_benchmark.R`
   (independent of the rest) and `run_aireadi_priority_sensitivities.R`, then
   `run_censor_mapping_sensitivity.R CONFIG RESULT_ROOT [PRIORITY_RESULT_ROOT]`
   (it reads the priority run from its third argument, or from
   `outputs.aireadi_priority_sensitivity_dir`), then
   `summarize_censored_handling_prespec.R` on the folder that
   `run_censor_mapping_sensitivity.R` wrote.
3. Figure S2: `draw_figure_s2_clock_conflict_example.R` needs no data.

## Status of each rule

A rule is **implemented** when code in this repository detects it and a
synthetic test shows it working; otherwise it is **proposed**. Currently 30
rules are implemented and 4 are proposed. `analysis/config/rule_verification.yaml`
names the test for each rule and states the limits of what it shows.

## Running the checks

These checks test the code, not your data. Each test runs part of the
program on small synthetic files whose answers are known in advance and
fails if the program gives a different answer. Run all of them after any
change to the code or the configuration, and before opening a pull request;
do not merge while any test prints `FAILED`. To audit a dataset you do not
need them: `examples/synthetic_setup/run_all.R` confirms that an installation
works (see `docs/RUN_ON_YOUR_DATA.md`).

```bash
for t in analysis/tests/*.R; do Rscript "$t" || echo "FAILED: $t"; done
Rscript analysis/scripts/validate_cgm_configuration.R
python3 analysis/scripts/render_error_dictionary.py
```

The Python schema checks need `pip install -r analysis/requirements-validation.txt`:

```bash
python3 analysis/scripts/validate_config_schemas.py
python3 analysis/tests/config_schema_validation_test.py
```

## Adding or changing an entry

1. Edit the rule in `analysis/config/cgm_quality_checklist.yaml`.
2. Add its evidence to `rule_evidence_basis.yaml`, citing sources from
   `evidence_registry.yaml`.
3. Add a synthetic test, register it in `rule_verification.yaml`, and mark the
   rule implemented only when the test passes.
4. Add the plain definition and reference detector to
   `analysis/scripts/error_dictionary_entries.py`.
5. Run the checks above and rebuild the dictionary.

## License

Code is released under the MIT License (`LICENSE`). The dictionary content and
the synthetic test data are released under CC BY 4.0 (`LICENSE-CC-BY-4.0.md`);
that file lists which paths it covers.
