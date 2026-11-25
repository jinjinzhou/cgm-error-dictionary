# analysis/R

Function libraries. Nothing here runs on its own: programs in
`analysis/scripts/` and tests in `analysis/tests/` load these files with
`source()`.

| File | Used by | Holds |
|---|---|---|
| `cgm_workflow.R` | most programs | Shared functions: configuration, timestamp parsing, AI-READI conversion, the injection test |
| `cgm_device_profiles.R` | audit engines | Device profiles: codes, range, reading interval |
| `cgm_cleaning_decision.R` | step 3 | The decision engine |
| `cgm_cleaning_apply.R` | step 5 | The cleaning engine |
| `cgm_clinical_metrics.R` | `cgm_workflow.R` | Time in range, GMI, and the other metric definitions |
| `project_paths.R` | step 1 | Portable paths in generated files |
| `agent_view.R` | the agent workflow scripts | Reads `agent_access.yaml`, stops unless `ai_use` is allowed, and shortens counts below `min_cell` |
| `privacy_release_preflight.R` | release check | The privacy scan |
| `reference_detectors.R` | paper scripts, tests | Counting detectors for the 14 record-level entries; the logic behind the public-dataset counts |
| `cgm_sequence_rules.R`, `cgm_shift_and_missingness_rules.R` | both audit engines | Sequence rules, DUP-004 and COMPLETE-003 in the audit; detection only, routed to review |
| `cgm_quality_handlers.R`, `cgm_selective_missingness.R` | audit engines, tests | The tested DUP-004 and COMPLETE-003 detectors |
| `cgm_interpolation_checks.R`, `cgm_idempotence.R` | outside the audit | ANALYSIS-002 on resampled data; PROV-003 by comparing two runs |
| `cgm_coverage_checks.R`, `cgm_unit_checks.R` | both audit engines | COMPLETE-002 window coverage; FILE-003 unit-switch screen |
| `cgm_time_semantics.R`, `cgm_patient_sensitivity.R`, `dup004_benchmark.R` | paper sensitivity scripts, `validate_cgm_configuration.R`, tests, benchmarks | TIME-002 transmitter-clock comparison, VALUE-005 sensitivity, DUP-004 benchmark; not called by the audit engines |
| `censored_handling_prespec.R` | `censored_handling_prespec_test.R` (the VHA scripts that used it are not included) | Section 6: metrics without Low and High readings, derived from per-patient counts |
