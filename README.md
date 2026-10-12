# CGM Error Dictionary

A catalog of the ways real-world continuous glucose monitoring (CGM) data go
wrong, with a reference implementation that detects them. Each of the 34
entries gives a plain definition, a detection signature with its parameters, a
default action, a reference detector, and the published sources behind it;
12 entries also have a small worked example. Pick up one entry and drop it into your own pipeline, or run
the whole audit on a Parquet file.

Open `docs/error_dictionary/cgm_error_dictionary.html` in a browser to read the
dictionary.

## How the repository fits together

Three parts: **the dictionary** (what can go wrong in CGM data), **the
pipeline** (code that checks a dataset against the dictionary and, with a
named approval, cleans a copy), and **the evidence** (tests, examples, and the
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

Only eight entries can change data, and only after a named approval: six
remove records (TIME-001, VALUE-002, DUP-001, VALUE-001, VALUE-004, ID-001)
and two standardize values (FILE-003, VALUE-003). Every other entry is
reported, never applied.

| You want to | Run | Read first |
|---|---|---|
| Check and clean your own data | `generate_profile_from_intake.R`, then `audit_decide_clean.R` | `docs/RUN_ON_YOUR_DATA.md` |
| Only check, never clean | `audit_cgm.R` | the same guide, step 4 (the guide numbers its own steps) |
| Check that a rerun gives the same result | `check_idempotence.R` | the same guide, step 6 |
| Check files before sharing them | `preflight_release_privacy.R` | the same guide, step 7 |
| See the whole pipeline on synthetic data, checked against the paper | `examples/paper_demo/run_paper_demo.R` | `examples/paper_demo/README.md` |
| Read the dictionary | open `docs/error_dictionary/cgm_error_dictionary.html` | |
| Know what a file does | | `analysis/scripts/README.md`, `analysis/R/README.md` |

Files are named by what they do, not by step, and follow a common layout for
R projects: functions in `R/`, programs in `scripts/`, settings in `config/`,
tests in `tests/`. A few files serve neither the pipeline nor the paper and
are kept from earlier versions: `analysis/scripts/audit_checklist_schema.R`
(its checks are repeated by `validate_cgm_configuration.R`),
`analysis/R/cgm_hypoglycemia_event_analysis.R` with
`hypoglycemia_event_analysis_test.R`, and
`analysis/config/adjudication_protocol.yaml` with its test.
`examples/synthetic_setup/02_generate_profile_from_intake.R` only runs
`analysis/scripts/generate_profile_from_intake.R` on the example's intake.

## No data in this repository

This repository holds the dictionary, code, and synthetic test data only.
Never commit participant-level data, real dataset outputs, credentials, or
local paths to protected storage. The `.gitignore` blocks Parquet, RDS, Excel,
and SAS files and all `results/` folders; the only tracked Parquet file is the
synthetic example.

## Quick start

Tested with R 4.6.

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
input.

## Layout

| Path | What it holds |
|---|---|
| `analysis/config/cgm_quality_checklist.yaml` | The governed rule catalog: identifiers, signatures, parameters, actions, certainty, severity, status |
| `analysis/config/rule_verification.yaml` | Which test verifies each rule, and what it does not show |
| `analysis/config/rule_evidence_basis.yaml` | The external evidence behind each rule |
| `analysis/config/evidence_registry.yaml` | The published sources the dictionary cites |
| `analysis/scripts/error_dictionary_entries.py` | Plain definitions, reference detectors, examples, and model-training notes |
| `analysis/scripts/render_error_dictionary.py` | Builds the HTML dictionary and its JSON export |
| `analysis/scripts/` | All command-line programs, grouped by purpose in its README; the main program is `audit_decide_clean.R` |
| `analysis/R/` | The audit, cleaning-decision, and cleaning engine (see its README) |
| `analysis/tests/` | Tests on synthetic and deterministic data |
| `analysis/tool_audit/` | Synthetic test files and scripts for testing other CGM tools |
| `examples/synthetic_setup/` | End-to-end example on synthetic data |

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
