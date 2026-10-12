# analysis/scripts

Command-line programs. Each one reads settings from `analysis/config/` and
calls functions in `analysis/R/`. Run them from the repository root with
`Rscript` (or `python3` for `.py`).

## 1. Run the pipeline on a dataset

The main program is `audit_decide_clean.R`: it runs steps 2 to 6 with a gate
between each. The other files are its steps, for running one at a time.

| Step | File | Does |
|---|---|---|
| 1 | `generate_profile_from_intake.R` | Turns the intake answers and the Parquet footer into a dataset profile |
| 2 | `audit_cgm.R` | Audits the data (picks one of the two engines below); never changes it |
| 2 | `run_cgm_quality_audit.R` | Audit engine for data that fit in memory |
| 2 | `run_cgm_quality_audit_partitioned.R` | Audit engine for large data, one participant bucket at a time |
| 2 | `preflight_cgm_quality_audit.R` | Checks from the footers alone that a large audit can run |
| 3 | `decide_cleaning_action.R` | Compares the audit with the cleaning policy; writes the review packet |
| 4 | (none) | A person approves by adding `--approved-by "Name"` |
| 5 | `run_cgm_cleaning.R` | Writes a cleaned copy and a per-record log, under the approved plan only |
| 2 to 6 | **`audit_decide_clean.R`** | **The main program** |
| after a rerun | `check_idempotence.R` | Compares two output folders of the same step; identical apart from run ids and times means the run is reproducible (PROV-003; added by pull request #7) |
| release | `preflight_release_privacy.R` | Scans files for identifying content before they are shared (PRIVACY-001) |

## 2. Keep the dictionary and its settings consistent

| File | Does | Run when |
|---|---|---|
| `render_error_dictionary.py` | Builds `docs/error_dictionary/` (HTML and JSON) | After any change to the checklist, verification, evidence, or `error_dictionary_entries.py` |
| `error_dictionary_entries.py` | The dictionary's plain-language text; read by the renderer, not run on its own | (edit, then render) |
| `validate_cgm_configuration.R` | Checks that the configuration files agree with each other | Before every pull request |
| `validate_config_schemas.py` | Checks the YAML files against their JSON schemas | Before every pull request |
| `validate_rule_evidence_basis.R` | Checks that every entry's evidence cites a registered source | After editing evidence |
| `audit_checklist_schema.R` | An older structure check of the checklist | Not used by anything else |

## 3. Reproduce the paper

| Paper | File |
|---|---|
| Table 4 (other CGM tools) | `build_tool_audit_fixtures.R`, then `analysis/tool_audit/` |
| DUP-004 benchmark | `run_dup004_background_recurrence_benchmark.R` |
| Section 4, AI-READI | `convert_aireadi_to_parquet.R`, `run_aireadi_benchmark.R`, `run_aireadi_priority_sensitivities.R` |
| Section 5, public datasets | `profile_public_cgm_source.R`, `convert_public_cgm_datasets.R`, `run_reference_detectors_public.R`, `summarize_public_audit.py` |
| Section 6, Low and High readings | `run_censor_mapping_sensitivity.R`, `summarize_censored_handling_prespec.R`, `check_censored_handling_against_aireadi.R` |
| Figures 3 and S2 | `draw_figure3_dose_response.R`, `draw_figure_s2_clock_conflict_example.R` |

The order within each row, and what each reads, is in the main `README.md`
under "Scripts behind the paper's analyses".
