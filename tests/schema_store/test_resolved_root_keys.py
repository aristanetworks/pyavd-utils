# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
"""Validation metadata supports schema lookup without retaining the validated document."""

from __future__ import annotations

import subprocess
import sys
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from pathlib import Path


def test_validation_resolved_root_keys_and_schema_lookup(tmp_path: Path) -> None:
    # Store initialization is process-wide. Use a separate process for this self-contained
    # dynamic schema rather than replacing the schema used by the rest of the test suite.
    script = r"""
import json
import sys
from pathlib import Path

import pytest

from pyavd_utils.schema_store import ResolvedRootKeys, SchemaName, get_schema_info, init_store_from_file
from pyavd_utils.validation import Configuration, get_validated_data, validate_json
from pyavd_utils_gen.schema_store import compile_schema_archive

source_items = {"type": "dict", "keys": {"key": {"type": "str"}}}
selected_schema = {
    "type": "list", "primary_key": "name", "items": {
        "type": "dict", "keys": {"name": {"type": "str"}}
    }
}
schema = {
    "type": "dict", "allow_other_keys": True,
    "keys": {
        "node_type_keys": {"type": "list", "items": source_items, "default": [{"key": "standard_nodes"}]},
        "connected_endpoints_keys": {"type": "list", "items": source_items, "default": [{"key": "standard_endpoints"}]},
        "network_services_keys": {
            "type": "list", "default": [{"name": "standard_services"}],
            "items": {"type": "dict", "keys": {"name": {"type": "str"}}}
        },
        "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}, "default": ["custom_"]},
        "custom_node_type_keys": {"type": "list", "items": source_items, "default": [{"key": "default_nodes"}]},
    },
    "dynamic_keys": {
        "node_type_keys.key": selected_schema,
        "connected_endpoints_keys.key": selected_schema,
        "network_services_keys.name": selected_schema,
        "custom_node_type_keys.key": selected_schema,
    },
}
directory = Path(sys.argv[1])
source, archive = directory / "schemas.json", directory / "schemas.rkyv"
eos_config = {"type": "dict", "allow_other_keys": True, "keys": {"interfaces": selected_schema}}
source.write_text(json.dumps({"avd_design": schema, "eos_config": eos_config}), encoding="utf-8")
compile_schema_archive(source, archive)
init_store_from_file(archive)
document = json.dumps({
    "node_type_keys": [{"key": "nodes"}],
    "custom_node_type_keys": [],
    "nodes": [{"name": "leaf"}],
})
result = validate_json(document, SchemaName.AvdDesign)
assert not result.violations
selections = result.resolved_root_keys
assert isinstance(selections, ResolvedRootKeys)
assert result.resolved_root_keys is selections
with pytest.raises(TypeError):
    ResolvedRootKeys()
with pytest.raises(TypeError):
    selections["nodes"]
with pytest.raises(AttributeError):
    result.resolved_root_keys = selections
with pytest.raises(TypeError):
    get_schema_info(SchemaName.AvdDesign, ["nodes"], {})
info = get_schema_info(SchemaName.AvdDesign, ["nodes"], selections)
assert (info.schema_type, info.primary_key) == ("list", "name")
info = get_schema_info(SchemaName.AvdDesign, ["nodes", "0", "name"], selections)
assert (info.schema_type, info.primary_key) == ("str", None)
assert get_schema_info(SchemaName.AvdDesign, ["unknown"], selections) is None
coerced_result = get_validated_data(document, SchemaName.AvdDesign)
assert coerced_result.validation_result is coerced_result.validation_result
coerced_selections = coerced_result.validation_result.resolved_root_keys
assert coerced_result.validation_result.resolved_root_keys is coerced_selections
assert get_schema_info(SchemaName.AvdDesign, ["nodes"], coerced_selections).primary_key == "name"
for payload in [{}, {"nodes": None}, {"nodes": False}]:
    other_document = json.dumps({"node_type_keys": [{"key": "nodes"}], **payload})
    other_selections = validate_json(other_document, SchemaName.AvdDesign).resolved_root_keys
    info = get_schema_info(SchemaName.AvdDesign, ["nodes"], other_selections)
    if "nodes" in payload:
        assert info.primary_key == "name"
    else:
        assert info is None
for payload in [{}, {"default_nodes": []}, {"default_nodes": None}, {"default_nodes": False}]:
    default_selections = validate_json(json.dumps(payload), SchemaName.AvdDesign).resolved_root_keys
    info = get_schema_info(SchemaName.AvdDesign, ["default_nodes"], default_selections)
    if "default_nodes" in payload:
        assert info.primary_key == "name"
    else:
        assert info is None
empty_selections = validate_json(
    '{"node_type_keys": [], "custom_node_type_keys": []}', SchemaName.AvdDesign
).resolved_root_keys
assert isinstance(empty_selections, ResolvedRootKeys)
for key in ["standard_nodes", "standard_endpoints", "standard_services", "default_nodes", "custom_interfaces"]:
    assert get_schema_info(SchemaName.AvdDesign, [key]).primary_key == "name"
    assert get_schema_info(SchemaName.AvdDesign, [key], None).primary_key == "name"
    assert get_schema_info(SchemaName.AvdDesign, [key], empty_selections) is None
static_info = get_schema_info(SchemaName.AvdDesign, ["node_type_keys"], empty_selections)
assert (static_info.schema_type, static_info.primary_key) == ("list", None)
for prefix in ["custom_", 123]:
    key = f"{prefix}interfaces"
    custom_document = json.dumps({"custom_structured_configuration_prefix": [prefix], key: [{"name": "Ethernet1"}]})
    custom_result = validate_json(custom_document, SchemaName.AvdDesign)
    assert not custom_result.violations
    custom_selections = custom_result.resolved_root_keys
    del custom_result, custom_document
    assert get_schema_info(SchemaName.AvdDesign, [key], custom_selections).primary_key == "name"
    assert get_schema_info(SchemaName.AvdDesign, [key, "0", "name"], custom_selections).schema_type == "str"
    coerced_selections = get_validated_data(
        json.dumps({"custom_structured_configuration_prefix": [prefix], key: []}), SchemaName.AvdDesign
    ).validation_result.resolved_root_keys
    assert get_schema_info(SchemaName.AvdDesign, [key], coerced_selections).primary_key == "name"
empty_selections = validate_json(
    '{"custom_structured_configuration_prefix": [], "custom_interfaces": []}', SchemaName.AvdDesign
).resolved_root_keys
assert get_schema_info(SchemaName.AvdDesign, ["custom_interfaces"], empty_selections) is None

for configuration in [
    Configuration(),
    Configuration(prevent_unknown_custom_structured_config_keys=False),
    Configuration(prevent_unknown_custom_structured_config_keys=True),
]:
    for prefix in [None, "custom_", 123]:
        actual_prefix = "custom_" if prefix is None else str(prefix)
        unknown = f"{actual_prefix}unknown"
        payload = {
            unknown: True, f"{actual_prefix}interfaces": [], f"{actual_prefix}_note": "kept",
            "_private": "kept", "unknown_root_key": "kept", "custom_node_type_keys": [],
            "network_services_keys": [{"name": "custom_dynamic"}], "custom_dynamic": [],
        }
        if prefix is not None:
            payload["custom_structured_configuration_prefix"] = [prefix]
        validated = validate_json(json.dumps(payload), SchemaName.AvdDesign, configuration)
        expected = [([unknown], "Invalid key.")] if configuration.prevent_unknown_custom_structured_config_keys else []
        assert [(violation.path, violation.message) for violation in validated.violations] == expected
        assert get_schema_info(SchemaName.AvdDesign, [unknown], validated.resolved_root_keys) is None
        rebuilt = get_validated_data(json.dumps(payload), SchemaName.AvdDesign, configuration)
        assert [(violation.path, violation.message) for violation in rebuilt.validation_result.violations] == expected
        if expected:
            assert rebuilt.validated_data is None
        else:
            assert json.loads(rebuilt.validated_data)[unknown] is True
    assert not validate_json('{"unknown": true}', SchemaName.EosConfig, configuration).violations

del result, document
assert get_schema_info(SchemaName.AvdDesign, ["nodes"], selections).primary_key == "name"

"""
    result = subprocess.run([sys.executable, "-c", script, str(tmp_path)], capture_output=True, text=True, check=False)  # noqa: S603
    assert result.returncode == 0, result.stdout + result.stderr
