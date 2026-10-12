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
| `privacy_release_preflight.R` | release check | The privacy scan |
| `reference_detectors.R` | paper scripts, tests | One counting detector per entry; the logic behind the public-dataset counts |
| `cgm_quality_handlers.R`, `cgm_time_semantics.R`, `cgm_patient_sensitivity.R`, `cgm_selective_missingness.R`, `dup004_benchmark.R` | tests, validation, benchmarks | Detectors and sensitivity analyses for DUP-004, TIME-002, VALUE-005, COMPLETE-003 and others, not yet called by the audit engines |
| `censored_handling_prespec.R` | paper, section 6 | The Low/High derivation |
| `cgm_hypoglycemia_event_analysis.R` | its own tests | Hypoglycemia events; not used by the pipeline or the paper |
