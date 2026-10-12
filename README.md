# CGM Error Dictionary

A catalog of the ways real-world continuous glucose monitoring (CGM) data go
wrong, with a reference implementation that detects them. Each of the 34
entries gives a plain definition, a detection signature with its parameters, a
default action, a reference detector, a small worked example, and the published
sources behind it. Pick up one entry and drop it into your own pipeline, or run
the whole audit on a Parquet file.

Open `docs/error_dictionary/cgm_error_dictionary.html` in a browser to read the
dictionary.

`docs/ARCHITECTURE.md` shows how the parts of the repository fit together and
what each file is for.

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
