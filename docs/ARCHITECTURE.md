# How the repository fits together

The repository has three parts: **the dictionary** (what can go wrong in CGM
data), **the pipeline** (code that checks a dataset against the dictionary
and, with approval, cleans it), and **the evidence** (tests, examples, and
the scripts behind the paper). Everything else supports one of these.

```text
                 ┌────────────────────────── THE DICTIONARY ──────────────────────────┐
                 │ cgm_quality_checklist.yaml  34 entries: signature, certainty,      │
                 │                             default action, status                 │
                 │ error_dictionary_entries.py plain definitions, detectors, examples │
                 │        └─> render_error_dictionary.py -> docs/error_dictionary/    │
                 └────────────────────────────────┬────────────────────────────────────┘
                                                  │ read by
 ┌──────────────────────────────────────── THE PIPELINE ─────────────────────────────────────────┐
 │                                                                                               │
 │  your data (Parquet) + analyst_intake.csv                                                     │
 │        │                                                                                      │
 │  1 INTAKE    generate_profile_from_intake.R  -> dataset_profile.generated.yaml                │
 │        │                                                                                      │
 │  2 AUDIT     audit_cgm.R  ── picks an engine ──> run_cgm_quality_audit.R  (in memory)         │
 │        │                                     └─> run_cgm_quality_audit_partitioned.R (large)  │
 │        │     -> quality_report.md, quality_summary.csv, quality_issues.parquet                │
 │        │                                                                                      │
 │  3 DECIDE    decide_cleaning_action.R + cleaning_decision_policy.yaml                         │
 │        │     -> cleaning_decision.md (the review packet)                                      │
 │        │     verdict: no cleaning / automatic / HUMAN REVIEW / blocked                        │
 │        │                                                                                      │
 │  4 APPROVE   a person reads the packet and reruns with --approved-by "Name"                   │
 │        │     (a decision, not a script: the name is recorded in the cleaning manifest)        │
 │        │                                                                                      │
 │  5 CLEAN     run_cgm_cleaning.R  -> observations_cleaned.parquet, cleaning_log.parquet,       │
 │        │                            cleaning_manifest.yaml                                    │
 │  6 RE-AUDIT  audit_cgm.R on the cleaned copy -> verification/                                 │
 │                                                                                               │
 │  audit_decide_clean.R runs steps 2 to 6 with a gate between each.                             │
 └───────────────────────────────────────────────────────────────────────────────────────────────┘
```

The input file is never changed. Only eight entries can change data, and
only through steps 3 to 5: six that remove records (TIME-001, VALUE-002,
DUP-001, VALUE-001, VALUE-004, ID-001) and two that standardize values
(FILE-003, VALUE-003). `cleaning_decision_policy.yaml` lists them and their
limits. Every other entry is reported, never applied.

## What to run

| You want to | Run | Read first |
|---|---|---|
| Check your own data | `generate_profile_from_intake.R`, then `audit_decide_clean.R` | `docs/RUN_ON_YOUR_DATA.md` |
| Only check, never clean | `audit_cgm.R` | the same guide, step 4 |
| See the whole pipeline on synthetic data, checked against the paper | `examples/paper_demo/run_paper_demo.R` | `examples/paper_demo/README.md` |
| Read the dictionary | open `docs/error_dictionary/cgm_error_dictionary.html` | |
| Check that the repository is consistent | the loop over `analysis/tests/*.R`, `validate_cgm_configuration.R`, `render_error_dictionary.py` | `README.md`, Running the checks |

## Every file, by role

### The dictionary (`analysis/config/` and `analysis/scripts/`)

| File | Role |
|---|---|
| `cgm_quality_checklist.yaml` | The governed catalog: 34 entries, their signatures, parameters, certainty, severity, default action, and status. The single source of truth |
| `rule_verification.yaml` | Which test shows each entry working, and the limits of that evidence |
| `rule_evidence_basis.yaml` | The published evidence behind each entry |
| `evidence_registry.yaml` | The published sources the dictionary cites |
| `error_dictionary_entries.py` | Plain-language definitions, reference detectors, worked examples, model-training notes |
| `render_error_dictionary.py` | Builds `docs/error_dictionary/cgm_error_dictionary.html` and its JSON export |
| `schemas/*.schema.json` | The required fields and allowed values of the YAML files |

### Settings the pipeline reads (`analysis/config/`)

| File | Role |
|---|---|
| `device_profiles.yaml` | What each device reports: Low/High codes, measuring range, reading interval |
| `profiles.yaml` | Which entries an audit runs (audit profiles) |
| `cleaning_decision_policy.yaml` | Which entries may change data, within what limits, and whether a person has signed the policy |
| `analysis_config.yaml` | Paths and shared settings for the analysis scripts |
| `data_contract.yaml` | The canonical columns and their meaning |
| `clinical_metrics.yaml` | Definitions of time in range, GMI, and the other metrics |
| `privacy_release_policy.yaml` | What the release check scans for before files are shared |
| `adjudication_protocol.yaml` | How people review flagged readings, for entries that need judgment |
| `interoperability_crosswalk.yaml` | How the canonical columns map to HL7 FHIR |
| `dataset_profile.example.yaml`, `release_privacy_declaration.example.yaml` | Templates |

### The pipeline (`analysis/scripts/`, entry points)

| Step | File | Role |
|---|---|---|
| 1 | `generate_profile_from_intake.R` | Turns intake answers and the Parquet footer into a dataset profile |
| 2 | `audit_cgm.R` | Starts the audit with the engine the profile names |
| 2 | `run_cgm_quality_audit.R`, `run_cgm_quality_audit_partitioned.R` | The two audit engines: in memory, and in participant buckets for large data |
| 2 | `preflight_cgm_quality_audit.R` | Checks, from footers only, that a large audit can run |
| 3 | `decide_cleaning_action.R` | Classifies an audit run against the policy and writes the review packet |
| 4 | none | A person approves by adding `--approved-by "Name"` to step 5 or to `audit_decide_clean.R` |
| 5 | `run_cgm_cleaning.R` | Applies only the recorded plan, with a named approval when required |
| 2 to 6 | `audit_decide_clean.R` | Runs the steps in order with a gate between each |
| release | `preflight_release_privacy.R` | Scans files before they are shared (PRIVACY-001) |

### The pipeline's libraries (`analysis/R/`)

| File | Used by | Role |
|---|---|---|
| `cgm_workflow.R` | most scripts | Shared functions: reading configuration, parsing timestamps, AI-READI conversion, the injection test |
| `cgm_device_profiles.R` | audit engines | Resolves and applies device profiles |
| `reference_detectors.R` | paper scripts, tests | One detector per entry, counts only; the logic behind the public-dataset counts |
| `cgm_cleaning_decision.R` | step 3 | The decision engine |
| `cgm_cleaning_apply.R` | step 5 | The cleaning engine |
| `cgm_clinical_metrics.R` | `cgm_workflow.R` | Metric definitions |
| `project_paths.R` | step 1 | Portable paths in generated files |
| `privacy_release_preflight.R` | release check | The privacy scan |
| `cgm_sequence_rules.R`, `cgm_shift_and_missingness_rules.R` | audit engines | TIME-003, DUP-002, DUP-003, TIME-004, BIN-001, VALUE-005 (pull request #4), and DUP-004 and COMPLETE-003 (their pull request), run in both engines and routed to review. The second file also names where ANALYSIS-001, ANALYSIS-002, PROV-003 and PRIVACY-001 are checked |
| `cgm_quality_handlers.R`, `cgm_selective_missingness.R` | audit engines, tests | The tested DUP-004 and COMPLETE-003 detectors the engines call |
| `cgm_time_semantics.R`, `cgm_patient_sensitivity.R`, `dup004_benchmark.R` | tests, benchmarks | TIME-002 transmitter-clock comparison and VALUE-005 / DUP-004 benchmarks; the audit engines do not call them |
| `cgm_interpolation_checks.R`, `cgm_idempotence.R` | outside the audit | ANALYSIS-002 on a resampled dataset; PROV-003 by comparing two runs (`check_idempotence.R`) |
| `cgm_hypoglycemia_event_analysis.R` | its own test only | Hypoglycemia event definitions; not used by the pipeline or the paper |

### The evidence

| Folder or file | Role |
|---|---|
| `analysis/tests/` | Tests on synthetic and deterministic data. Each `*_test.R` tests one part |
| `validate_cgm_configuration.R`, `validate_config_schemas.py`, `validate_rule_evidence_basis.R`, `audit_checklist_schema.R` | Check that the configuration files agree with each other and with their schemas |
| `examples/synthetic_setup/` | 141 synthetic rows with nine known errors, the intake, and the expected findings |
| `examples/paper_demo/` | The whole pipeline on that file, checked against the paper |
| `analysis/tool_audit/` | The 18 synthetic files and the scripts that ran four other CGM tools on them (paper Table 4) |
| `build_tool_audit_fixtures.R` | Builds those files |
| Paper analysis scripts (AI-READI, public datasets, Low/High, Figures 3 and S2) | Listed in `README.md`, Scripts behind the paper's analyses |
| `.claude/agents/`, `.codex/agents/` | The optional assistant |

## Why it is laid out this way

The layout follows a common convention for R analysis projects, not a rule:
reusable functions in `R/`, short command-line programs that call them in
`scripts/`, settings in `config/`, and tests in `tests/`. It keeps logic
testable (tests load `R/` directly) and settings separate from code (a
change of policy or device is a YAML edit, reviewed on its own). What the
convention does not show is the order in which a user runs the programs.

## Why it looks crowded

- **Files are named by what they do, not by step.** `generate_profile_from_intake.R`,
  `audit_cgm.R`, `decide_cleaning_action.R`, and `run_cgm_cleaning.R` are steps 1, 2, 3,
  and 5 of one pipeline, but nothing in their names says so.
- **Pipeline, paper, and maintenance scripts share one folder.** `analysis/scripts/`
  holds the user's entry points next to the paper's one-off analyses and the
  repository's own validation scripts.
- **Two runners exist for every engine.** Each step has a short script in
  `analysis/scripts/` and its logic in `analysis/R/`.
- **Some checks live outside the audit.** Four entries are about pipeline stages,
  reruns, derived data or releases rather than one dataset, so they have their own
  tools (see `docs/RUN_ON_YOUR_DATA.md`, step 6); TIME-002's transmitter-clock
  comparison has tested code the engines do not call yet.
- **Some files serve nothing in the pipeline, the paper, or the demo:**
  `audit_checklist_schema.R` (no script, test, or document calls it; the schema
  checks in `validate_config_schemas.py` cover the same ground),
  `cgm_hypoglycemia_event_analysis.R` with its two tests, `adjudication_protocol.yaml`
  with its test, and `examples/synthetic_setup/02_generate_profile_from_intake.R`
  (an older copy of `generate_profile_from_intake.R`). Each was useful in an earlier
  version of the project; whether to keep them is the maintainers' decision.

## A proposed reorganization (not yet done)

Moving files changes every path in the code, the tests, the documentation, and the
paper, and conflicts with every open pull request. It is best done once, after the open
pull requests are merged and before the version cited by the paper is tagged.

```text
pipeline/        the user's entry points, numbered by step
  1_intake.R           (generate_profile_from_intake.R)
  2_audit.R            (audit_cgm.R)
  3_decide.R           (decide_cleaning_action.R)
  5_clean.R            (run_cgm_cleaning.R; step 4, approval, is its --approved-by option)
  run_all.R            (audit_decide_clean.R)
  engines/             the two audit engines and the preflight
dictionary/      the catalog, its evidence, and the HTML build
config/          device profiles, audit profiles, the cleaning policy, schemas
lib/             what analysis/R/ holds now
paper/           the scripts behind the paper, by section
maintenance/     validation scripts
tests/
examples/
docs/
```

A smaller step with the same effect for readers, taken now: the paths stay,
and `analysis/scripts/README.md` and `analysis/R/README.md` sort their files
into these groups.
