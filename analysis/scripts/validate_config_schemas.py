#!/usr/bin/env python3
"""Validate the public CGM YAML files against JSON Schema Draft 2020-12.

This is a developer/release check. Analysts can run the audit without Python;
their editor may use the schema comments embedded in the YAML files.
"""

from __future__ import annotations

import argparse
import hashlib
from datetime import datetime, timezone
from importlib.metadata import version
import json
from pathlib import Path
import sys

import yaml
from jsonschema import Draft202012Validator
from yaml.constructor import ConstructorError
from yaml.resolver import BaseResolver


class NoDatesSafeLoader(yaml.SafeLoader):
    """Safe loader preserving ISO dates and rejecting duplicate mapping keys."""


for first_character, resolvers in list(
    NoDatesSafeLoader.yaml_implicit_resolvers.items()
):
    NoDatesSafeLoader.yaml_implicit_resolvers[first_character] = [
        (tag, pattern)
        for tag, pattern in resolvers
        if tag != "tag:yaml.org,2002:timestamp"
    ]


def construct_unique_mapping(loader, node, deep=False):
    """Construct a mapping and fail instead of silently overwriting a key."""
    loader.flatten_mapping(node)
    mapping = {}
    for key_node, value_node in node.value:
        key = loader.construct_object(key_node, deep=deep)
        try:
            duplicate = key in mapping
        except TypeError as error:
            raise ConstructorError(
                "while constructing a mapping",
                node.start_mark,
                "found an unhashable mapping key",
                key_node.start_mark,
            ) from error
        if duplicate:
            raise ConstructorError(
                "while constructing a mapping",
                node.start_mark,
                f"found duplicate key {key!r}",
                key_node.start_mark,
            )
        mapping[key] = loader.construct_object(value_node, deep=deep)
    return mapping


NoDatesSafeLoader.add_constructor(
    BaseResolver.DEFAULT_MAPPING_TAG,
    construct_unique_mapping,
)


ANALYSIS_ROOT = Path(__file__).resolve().parents[1]
CORE_PAIRS = (
    (
        ANALYSIS_ROOT / "config" / "schemas" / "dataset_profile.schema.json",
        ANALYSIS_ROOT / "config" / "dataset_profile.example.yaml",
    ),
    (
        ANALYSIS_ROOT / "config" / "schemas" / "device_profiles.schema.json",
        ANALYSIS_ROOT / "config" / "device_profiles.yaml",
    ),
    (
        ANALYSIS_ROOT / "config" / "schemas" / "clinical_metrics.schema.json",
        ANALYSIS_ROOT / "config" / "clinical_metrics.yaml",
    ),
    (
        ANALYSIS_ROOT
        / "config"
        / "schemas"
        / "cgm_quality_checklist.schema.json",
        ANALYSIS_ROOT / "config" / "cgm_quality_checklist.yaml",
    ),
    (
        ANALYSIS_ROOT
        / "config"
        / "schemas"
        / "interoperability_crosswalk.schema.json",
        ANALYSIS_ROOT / "config" / "interoperability_crosswalk.yaml",
    ),
)
DEFAULT_PAIRS = CORE_PAIRS
GOVERNED_YAML_PATHS = tuple(sorted({
    *(ANALYSIS_ROOT / "config").glob("*.yaml"),
}))
SUMMARY_PATH = (
    ANALYSIS_ROOT
    / "results"
    / "configuration_schema_validation"
    / "schema_validation_summary.yaml"
)


def location(error) -> str:
    path = ".".join(str(part) for part in error.absolute_path)
    return path or "<document root>"


def load_yaml_text(text: str):
    """Load one YAML document with project-safe scalar and mapping semantics."""
    return yaml.load(text, Loader=NoDatesSafeLoader)


def load_yaml_document(path: Path):
    """Load one UTF-8 YAML file and reject ambiguous duplicate keys."""
    return load_yaml_text(path.read_text(encoding="utf-8"))


def validate_pair(schema_path: Path, document_path: Path) -> list[str]:
    schema = json.loads(schema_path.read_text(encoding="utf-8"))
    Draft202012Validator.check_schema(schema)
    document = load_yaml_document(document_path)
    validator = Draft202012Validator(schema)
    errors = sorted(
        validator.iter_errors(document),
        key=lambda error: tuple(str(part) for part in error.absolute_path),
    )
    return [
        f"{document_path}:{location(error)}: {error.message}"
        for error in errors
    ]


def md5(path: Path) -> str:
    digest = hashlib.md5()
    with path.open("rb") as source:
        for block in iter(lambda: source.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest()


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--core-only",
        action="store_true",
        help=(
            "Validate the five core framework schema-instance pairs "
            "(the same as the default)."
        ),
    )
    arguments = parser.parse_args()
    selected_pairs = CORE_PAIRS if arguments.core_only else DEFAULT_PAIRS
    failures: list[str] = []
    validated_pairs: list[dict[str, str]] = []
    strict_yaml_documents: list[dict[str, str]] = []
    for document_path in GOVERNED_YAML_PATHS:
        try:
            load_yaml_document(document_path)
        except yaml.YAMLError as error:
            failures.append(f"{document_path}: {error}")
        else:
            strict_yaml_documents.append({
                "document": str(document_path.relative_to(ANALYSIS_ROOT.parent)),
                "document_md5": md5(document_path),
            })
    for schema_path, document_path in selected_pairs:
        try:
            errors = validate_pair(schema_path, document_path)
        except (OSError, json.JSONDecodeError, yaml.YAMLError) as error:
            errors = [f"{document_path}: {error}"]
        if errors:
            failures.extend(errors)
        else:
            print(
                "PASS",
                document_path.relative_to(ANALYSIS_ROOT.parent),
                "against",
                schema_path.relative_to(ANALYSIS_ROOT.parent),
            )
            validated_pairs.append(
                {
                    "document": str(document_path.relative_to(ANALYSIS_ROOT.parent)),
                    "document_md5": md5(document_path),
                    "schema": str(schema_path.relative_to(ANALYSIS_ROOT.parent)),
                    "schema_md5": md5(schema_path),
                }
            )
    if failures:
        print("\n".join(failures), file=sys.stderr)
        return 1
    SUMMARY_PATH.parent.mkdir(parents=True, exist_ok=True)
    summary = {
        "validation_status": "passed",
        "validation_scope": "core" if arguments.core_only else "core_and_agent",
        "validated_utc": datetime.now(timezone.utc).replace(microsecond=0).isoformat(),
        "json_schema_draft": "2020-12",
        "validator": {
            "name": "python-jsonschema",
            "version": version("jsonschema"),
        },
        "yaml_loader": {
            "name": "PyYAML SafeLoader with duplicate-key rejection",
            "version": version("PyYAML"),
        },
        "strict_yaml_documents": strict_yaml_documents,
        "validated_pairs": validated_pairs,
        "claim_boundary": (
            "This rejects duplicate mapping keys across governed YAML files and "
            f"verifies structural conformance of the {len(selected_pairs)} selected "
            "schema-instance pairs. Scientific cross-file consistency, semantic correctness, rule "
            "correctness, clinical validity, FHIR instance "
            "or endpoint conformance, and execution on a new dataset require "
            "separate checks."
        ),
    }
    SUMMARY_PATH.write_text(
        yaml.safe_dump(summary, sort_keys=False),
        encoding="utf-8",
    )
    print("WROTE", SUMMARY_PATH.relative_to(ANALYSIS_ROOT.parent))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
