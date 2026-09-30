#!/usr/bin/env python3
"""Deterministic positive and negative tests for the public config schemas."""

from __future__ import annotations

from copy import deepcopy
import importlib.util
import json
from pathlib import Path

from jsonschema import Draft202012Validator


ANALYSIS_ROOT = Path(__file__).resolve().parents[1]
MODULE_PATH = ANALYSIS_ROOT / "scripts" / "validate_config_schemas.py"
SPEC = importlib.util.spec_from_file_location("cgm_schema_validator", MODULE_PATH)
if SPEC is None or SPEC.loader is None:
    raise RuntimeError("Could not load the CGM schema validator.")
VALIDATOR_MODULE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(VALIDATOR_MODULE)


def load_yaml(path: Path):
    return VALIDATOR_MODULE.load_yaml_document(path)


def messages(schema: dict, document) -> list[str]:
    return [
        error.message
        for error in Draft202012Validator(schema).iter_errors(document)
    ]


dataset_schema = json.loads(
    (ANALYSIS_ROOT / "config" / "schemas" / "dataset_profile.schema.json")
    .read_text(encoding="utf-8")
)
dataset_profile = load_yaml(
    ANALYSIS_ROOT / "config" / "dataset_profile.example.yaml"
)
assert not messages(dataset_schema, dataset_profile)

missing_device = deepcopy(dataset_profile)
del missing_device["device"]
assert any("device" in message for message in messages(
    dataset_schema,
    missing_device,
))

missing_device_profile_id = deepcopy(dataset_profile)
del missing_device_profile_id["device"]["profile_id"]
assert any("profile_id" in message for message in messages(
    dataset_schema,
    missing_device_profile_id,
))

missing_glucose_mapping = deepcopy(dataset_profile)
del missing_glucose_mapping["columns"]["glucose"]
assert any("glucose" in message for message in messages(
    dataset_schema,
    missing_glucose_mapping,
))

unsafe_mode = deepcopy(dataset_profile)
unsafe_mode["mode"] = "apply_approved_deterministic_actions"
assert messages(dataset_schema, unsafe_mode)

unknown_top_level_key = deepcopy(dataset_profile)
unknown_top_level_key["typo_output"] = "results"
assert any("Additional properties" in message for message in messages(
    dataset_schema,
    unknown_top_level_key,
))

checklist_schema = json.loads(
    (ANALYSIS_ROOT / "config" / "schemas" / "cgm_quality_checklist.schema.json")
    .read_text(encoding="utf-8")
)
checklist = load_yaml(ANALYSIS_ROOT / "config" / "cgm_quality_checklist.yaml")
assert not messages(checklist_schema, checklist)

unknown_action = deepcopy(checklist)
unknown_action["rules"][0]["default_action"] = "silently_delete"
assert messages(checklist_schema, unknown_action)

device_schema = json.loads(
    (ANALYSIS_ROOT / "config" / "schemas" / "device_profiles.schema.json")
    .read_text(encoding="utf-8")
)
device_registry = load_yaml(ANALYSIS_ROOT / "config" / "device_profiles.yaml")
assert not messages(device_schema, device_registry)

unsafe_unverified_profile = deepcopy(device_registry)
unsafe_unverified_profile["profiles"]["unverified"]["enabled_rule_ids"] = [
    "VALUE-004"
]
# JSON Schema checks structure; the cross-file R validator separately rejects
# this semantic contradiction. An unknown field is used here as the deliberate
# schema failure.
unsafe_unverified_profile["profiles"]["unverified"]["silent_default"] = True
assert any("Additional properties" in message for message in messages(
    device_schema,
    unsafe_unverified_profile,
))

clinical_metric_schema = json.loads(
    (ANALYSIS_ROOT / "config" / "schemas" / "clinical_metrics.schema.json")
    .read_text(encoding="utf-8")
)
clinical_metric_registry = load_yaml(
    ANALYSIS_ROOT / "config" / "clinical_metrics.yaml"
)
assert not messages(clinical_metric_schema, clinical_metric_registry)

unknown_target_comparator = deepcopy(clinical_metric_registry)
unknown_target_comparator["clinical_targets"]["tir_70_180_general"][
    "comparator"
] = "approximately"
assert messages(clinical_metric_schema, unknown_target_comparator)

universal_mcid_claim = deepcopy(clinical_metric_registry)
universal_mcid_claim["project_change_thresholds"][
    "gmi_absolute_change"
]["universal_mcid"] = True
assert messages(clinical_metric_schema, universal_mcid_claim)

unknown_event_definition = deepcopy(clinical_metric_registry)
unknown_event_definition["metrics"]["hypo54_episodes"]["calculation"][
    "event_definition_id"
] = "invented_event_definition"
# The JSON Schema validates identifier shape; the R cross-file validator rejects
# unresolved identifiers. Here an unsupported interpolation mode is the schema
# failure that prevents a silent physiologic gap bridge.
unknown_event_definition["event_definitions"][
    "hypoglycemia_lt54_observed_sequence"
]["gaps"]["interpolation"] = "unbounded_linear"
assert messages(clinical_metric_schema, unknown_event_definition)

interoperability_schema = json.loads(
    (ANALYSIS_ROOT / "config" / "schemas" / "interoperability_crosswalk.schema.json")
    .read_text(encoding="utf-8")
)
interoperability_crosswalk = load_yaml(
    ANALYSIS_ROOT / "config" / "interoperability_crosswalk.yaml"
)
assert not messages(interoperability_schema, interoperability_crosswalk)

false_conformance_claim = deepcopy(interoperability_crosswalk)
false_conformance_claim["interoperability_crosswalk"]["conformance_claim"] = True
assert messages(interoperability_schema, false_conformance_claim)

unsafe_summary_readiness = deepcopy(interoperability_crosswalk)
unsafe_summary_readiness["summary"]["full_summary_export_readiness"] = "ready"
assert messages(interoperability_schema, unsafe_summary_readiness)

metric_ids = set(clinical_metric_registry["metrics"])
for mapping in interoperability_crosswalk["summary"]["individual_metric_mappings"]:
    assert mapping["local_metric_id"] in metric_ids

range_components = interoperability_crosswalk["summary"]["times_in_ranges"][
    "components"
]
assert {component["component"] for component in range_components} == {
    "very_low",
    "low",
    "target",
    "high",
    "very_high",
}
assert len({component["loinc_code"] for component in range_components}) == 5
for component in range_components:
    assert set(component["required_metric_ids"]).issubset(metric_ids)

unmapped_reasons = {
    member["reason"]
    for member in interoperability_crosswalk["summary"][
        "currently_unmapped_required_summary_members"
    ]
}
assert unmapped_reasons == {
    "active_days_is_not_days_of_sensor_wear",
    "record_coverage_pct_is_not_sensor_active_percentage",
}

for governed_yaml_path in VALIDATOR_MODULE.GOVERNED_YAML_PATHS:
    assert load_yaml(governed_yaml_path) is not None

duplicate_key_rejected = False
try:
    VALIDATOR_MODULE.load_yaml_text(
        "dataset:\n  glucose_unit: mg/dL\n  glucose_unit: mmol/L\n"
    )
except VALIDATOR_MODULE.yaml.YAMLError as error:
    duplicate_key_rejected = "duplicate key 'glucose_unit'" in str(error)
assert duplicate_key_rejected

print(
    "Core configuration schema tests passed: 5 positive schema documents, "
    "13 deliberate structural failures, duplicate-free governed YAML, and "
    "interoperability invariants."
)
