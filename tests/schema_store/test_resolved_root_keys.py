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
from typing import get_args

import pytest

from pyavd_utils.schema_store import (
    DynamicKeySource, DynamicRootKeySource, ResolvedRootKey, RootKeySource,
    get_schema_info, init_store_from_file,
)
from pyavd_utils.validation import get_validated_data, validate_json, validate_json_with_adhoc_schema
from pyavd_utils_gen.schema_store import compile_schema_archive

schema = {
    "type": "dict",
    "keys": {
        "node_type_keys": {"type": "list", "items": {"type": "dict", "keys": {"key": {"type": "str"}}}},
    },
    "dynamic_keys": {"node_type_keys.key": {
        "type": "list", "primary_key": "name", "items": {
            "type": "dict", "keys": {"name": {"type": "str"}}
        }
    }},
}
directory = Path(sys.argv[1])
source, archive = directory / "schemas.json", directory / "schemas.rkyv"
source.write_text(json.dumps({"avd_design": schema}), encoding="utf-8")
compile_schema_archive(source, archive)
init_store_from_file(archive)
document = json.dumps({
    "node_type_keys": [{"key": "nodes"}],
    "nodes": [{"name": "leaf"}],
})
result = validate_json(document, "avd_design")
expected = {"nodes": ResolvedRootKey(DynamicRootKeySource("node_type_keys.key"))}
assert not result.violations
assert result.resolved_root_keys == expected
assert get_validated_data(document, "avd_design").validation_result.resolved_root_keys == expected
selection = result.resolved_root_keys["nodes"]
assert isinstance(selection, ResolvedRootKey)
assert isinstance(selection.source, RootKeySource)
assert selection.source.kind == "dynamic"
assert selection.source.dynamic_key_source == "node_type_keys.key"
assert not hasattr(selection, "schema_id")
assert not hasattr(selection.source, "schema_id")
assert not hasattr(result, "resolved_dynamic_keys")
assert "node_type_keys.key" in repr(selection)
with pytest.raises(AttributeError):
    selection.source = DynamicRootKeySource("network_services_keys.name")
with pytest.raises(AttributeError):
    selection.source.dynamic_key_source = "network_services_keys.name"
info = get_schema_info("avd_design", ["nodes"], resolved_root_keys=result.resolved_root_keys)
assert (info.schema_type, info.primary_key) == ("list", "name")
info = get_schema_info("avd_design", ["nodes", "0", "name"], resolved_root_keys=result.resolved_root_keys)
assert (info.schema_type, info.primary_key) == ("str", None)
assert get_schema_info("avd_design", ["nodes"], {}) is None
for payload in [{}, {"nodes": None}]:
    document_without_payload = json.dumps({"node_type_keys": [{"key": "nodes"}], **payload})
    selections = validate_json(document_without_payload, "avd_design").resolved_root_keys
    assert selections == expected
    assert get_schema_info("avd_design", ["nodes"], selections).primary_key == "name"
# Ad hoc validation uses a separate store with different schema-table contents.
# Python records carry source metadata, so their store-local IDs cannot select an unrelated node.
adhoc_schema = json.loads(json.dumps(schema))
adhoc_schema["keys"]["extra"] = {"type": "list", "items": {"type": "bool"}}
adhoc_selections = validate_json_with_adhoc_schema(document, json.dumps(adhoc_schema)).resolved_root_keys
assert adhoc_selections == expected
assert get_schema_info("avd_design", ["nodes"], adhoc_selections).primary_key == "name"
static_info = get_schema_info("avd_design", ["node_type_keys"], {"node_type_keys": expected["nodes"]})
assert (static_info.schema_type, static_info.primary_key) == ("list", None)
with pytest.raises(ValueError, match="Unsupported dynamic-key source 'unknown'"):
    DynamicRootKeySource("unknown")
with pytest.raises(TypeError):
    get_schema_info("avd_design", ["nodes"], {"nodes": "node_type_keys.key"})
assert set(get_args(DynamicKeySource)) == {
    "node_type_keys.key", "custom_node_type_keys.key", "connected_endpoints_keys.key",
    "custom_connected_endpoints_keys.key", "network_services_keys.name",
}
for source in get_args(DynamicKeySource):
    # Every allowed Python string is accepted by the Rust conversion, even if this
    # particular schema does not declare that source.
    info = get_schema_info("avd_design", ["nodes"], {"nodes": ResolvedRootKey(DynamicRootKeySource(source))})
    assert (info is not None) == (source == "node_type_keys.key")
"""
    result = subprocess.run([sys.executable, "-c", script, str(tmp_path)], capture_output=True, text=True, check=False)  # noqa: S603
    assert result.returncode == 0, result.stdout + result.stderr
