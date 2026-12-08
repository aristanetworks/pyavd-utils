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

from pyavd_utils.schema_store import (
    DynamicKeySource, ResolvedRootKey, RootKeySource, SchemaName,
    get_schema_info, init_store_from_file,
)
from pyavd_utils.validation import get_validated_data, validate_json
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
result = validate_json(document, SchemaName.AvdDesign)
expected = {"nodes": ResolvedRootKey(RootKeySource.Dynamic(DynamicKeySource.NodeTypes))}
assert not result.violations
assert result.resolved_root_keys == expected
assert get_validated_data(document, SchemaName.AvdDesign).validation_result.resolved_root_keys == expected
selection = result.resolved_root_keys["nodes"]
assert isinstance(selection, ResolvedRootKey)
assert isinstance(selection.source, RootKeySource)
assert isinstance(selection.source, RootKeySource.Dynamic)
assert selection.source.dynamic_key_source == DynamicKeySource.NodeTypes
assert not hasattr(selection, "schema_id")
assert not hasattr(selection.source, "schema_id")
assert not hasattr(result, "resolved_dynamic_keys")
assert "NodeTypes" in repr(selection)
with pytest.raises(AttributeError):
    selection.source = RootKeySource.Dynamic(DynamicKeySource.NetworkServices)
with pytest.raises(AttributeError):
    selection.source.dynamic_key_source = DynamicKeySource.NetworkServices
info = get_schema_info(SchemaName.AvdDesign, ["nodes"], resolved_root_keys=result.resolved_root_keys)
assert (info.schema_type, info.primary_key) == ("list", "name")
info = get_schema_info(SchemaName.AvdDesign, ["nodes", "0", "name"], resolved_root_keys=result.resolved_root_keys)
assert (info.schema_type, info.primary_key) == ("str", None)
assert get_schema_info(SchemaName.AvdDesign, ["nodes"], {}) is None
for payload in [{}, {"nodes": None}]:
    document_without_payload = json.dumps({"node_type_keys": [{"key": "nodes"}], **payload})
    selections = validate_json(document_without_payload, SchemaName.AvdDesign).resolved_root_keys
    assert selections == expected
    assert get_schema_info(SchemaName.AvdDesign, ["nodes"], selections).primary_key == "name"
static_info = get_schema_info(SchemaName.AvdDesign, ["node_type_keys"], {"node_type_keys": expected["nodes"]})
assert (static_info.schema_type, static_info.primary_key) == ("list", None)
with pytest.raises(TypeError):
    RootKeySource.Dynamic("node_type_keys.key")
with pytest.raises(TypeError):
    get_schema_info(SchemaName.AvdDesign, ["nodes"], {"nodes": "node_type_keys.key"})
for source in [DynamicKeySource.NodeTypes, DynamicKeySource.CustomNodeTypes,
               DynamicKeySource.ConnectedEndpoints, DynamicKeySource.CustomConnectedEndpoints,
               DynamicKeySource.NetworkServices]:
    info = get_schema_info(SchemaName.AvdDesign, ["nodes"], {"nodes": ResolvedRootKey(RootKeySource.Dynamic(source))})
    assert (info is not None) == (source == DynamicKeySource.NodeTypes)
"""
    result = subprocess.run([sys.executable, "-c", script, str(tmp_path)], capture_output=True, text=True, check=False)  # noqa: S603
    assert result.returncode == 0, result.stdout + result.stderr
