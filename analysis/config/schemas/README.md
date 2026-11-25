# Configuration schemas

These JSON Schema Draft 2020-12 files make five YAML artifacts
machine-checkable:

- `dataset_profile.schema.json` checks the dataset profile generated from the
  analyst intake (and the hand-written example).
- `device_profiles.schema.json` checks the governed source-specific device registry.
- `clinical_metrics.schema.json` checks the governed metric, estimand, target,
  and project-change-threshold registry.
- `cgm_quality_checklist.schema.json` checks the governed master rule catalog.
- `interoperability_crosswalk.schema.json` checks the bounded design crosswalk
  from local Parquet fields and clinical metrics to the trial-use HL7 FHIR CGM
  Implementation Guide.

The separation is intentional. An analyst maps three required source columns,
declares time and glucose semantics, selects one governed device profile (the
quality profile defaults to `conservative_cgm_v1`), and chooses an output
location. The analyst does not
copy or edit the 34 scientific rules, device-specific thresholds, clinical
metric formulas, or population-specific targets. Selecting
`unverified` is allowed and causes device-dependent rules to be reported as not
executed instead of silently inheriting Dexcom assumptions.

The interoperability crosswalk is maintained centrally and is not completed
by a routine analyst. It deliberately declares `conformance_claim: false`,
blocks a full FHIR CGM summary while true days-of-wear and sensor-active
percentage are unavailable, and distinguishes the FHIR five mutually
exclusive range components from the project's cumulative TBR and TAR metrics.
Structural validation does not implement or certify a FHIR exporter.

The release validator also uses a strict safe YAML loader across all governed
configuration and evidence YAML
files. It rejects duplicate mapping keys instead of allowing the parser to
silently keep one value. JSON Schema alone cannot detect a key that was
overwritten before schema validation.

Editors that support the YAML Language Server can read the `$schema` comment
at the top of `dataset_profile.example.yaml` (generated profiles do not carry
it) and show errors while the user
types. The governed checklist schema is declared separately in
`analysis_config.yaml` so adding an editor comment does not change the frozen
catalog checksum. A release maintainer can perform standards-based validation
with:

```sh
python3 -m pip install -r analysis/requirements-validation.txt
python3 analysis/scripts/validate_config_schemas.py
```

The Python packages are release-validation dependencies only. The audit itself
remains an R workflow. Cross-file scientific checks—such as whether rule IDs
resolve, actions agree with the Parquet contract, metric boundaries and units
agree with the clinical registry, and target values agree across files—remain
in `analysis/scripts/validate_cgm_configuration.R`; JSON Schema does not
replace those checks.
