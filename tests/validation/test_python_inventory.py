# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
from collections import Counter
from collections.abc import Iterator, Mapping
from json import loads
from pathlib import Path

import pytest

from pyavd_utils.inventory import get_validated_python_inventory
from pyavd_utils.schema_store import SchemaName
from pyavd_utils.validation import Configuration

pytestmark = pytest.mark.usefixtures("init_store")


class RecordingMapping(Mapping):
    """Record root reads and fail if an irrelevant value is touched."""

    def __init__(self, values: dict) -> None:
        self._values = values
        self.reads: list[str] = []

    def __iter__(self) -> Iterator[str]:
        return iter(self._values)

    def __len__(self) -> int:
        return len(self._values)

    def __getitem__(self, key: str) -> object:
        self.reads.append(key)
        value = self._values[key]
        if isinstance(value, BaseException):
            raise value
        return value


def test_selector_pass_precedes_full_pass_and_reuses_loaded_selectors() -> None:
    # Deliberately place payloads before their selectors in iteration order.
    data = RecordingMapping(
        {
            "fabric_name": "FABRIC",
            "site_ethernet_interfaces": [{"name": "Ethernet1", "description": 42}],
            "custom_structured_configuration_prefix": ["site_"],
            "unrelated": AssertionError("must not load"),
        }
    )
    result = get_validated_python_inventory(data, SchemaName.AvdDesign)
    assert not result.input_errors
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert data.reads[0] == "custom_structured_configuration_prefix"
    assert Counter(data.reads)["custom_structured_configuration_prefix"] == 1
    assert "unrelated" not in data.reads
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data) == {
        "fabric_name": "FABRIC",
        "site_ethernet_interfaces": [{"name": "Ethernet1", "description": "42"}],
        "custom_structured_configuration_prefix": ["site_"],
    }


def test_invalid_selectors_stop_before_payload_access() -> None:
    data = RecordingMapping({"fabric_name": AssertionError("must not load"), "custom_structured_configuration_prefix": {"invalid": "mapping"}})
    result = get_validated_python_inventory(data, SchemaName.AvdDesign)
    assert result.validated_data is None
    assert result.validation_result is not None
    assert result.validation_result.violations[0].path == ["custom_structured_configuration_prefix"]
    assert data.reads == ["custom_structured_configuration_prefix"]


@pytest.mark.parametrize("selector", [[], None])
def test_explicit_prefix_selector_suppresses_default(selector: object) -> None:
    data = RecordingMapping(
        {
            "fabric_name": "FABRIC",
            "custom_structured_configuration_prefix": selector,
            "custom_structured_configuration_ethernet_interfaces": AssertionError("default disabled"),
        }
    )
    result = get_validated_python_inventory(data, SchemaName.AvdDesign)
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert "custom_structured_configuration_ethernet_interfaces" not in data.reads


def test_default_prefix_is_used_when_selector_absent() -> None:
    result = get_validated_python_inventory(
        {"fabric_name": "FABRIC", "custom_structured_configuration_ethernet_interfaces": [{"name": "Ethernet1", "description": 42}]},
        SchemaName.AvdDesign,
    )
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data)["custom_structured_configuration_ethernet_interfaces"][0]["description"] == "42"


def test_eos_warning_needs_key_presence_without_loading_value() -> None:
    data = RecordingMapping({"fabric_name": "FABRIC", "router_isis": AssertionError("must not template unused EOS config")})
    result = get_validated_python_inventory(data, SchemaName.AvdDesign, Configuration(warn_eos_config_keys=True), origin_getter=lambda _: "/vars.yml:2:3")
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert result.validation_result.ignored_eos_config_keys[0].path == ["router_isis"]
    assert data.reads == ["fabric_name"]
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data) == {"fabric_name": "FABRIC"}
    assert (["router_isis"], "/vars.yml:2:3", False) in result.origins


@pytest.mark.parametrize("schema", [SchemaName.EosConfig, SchemaName.CvDeploy])
def test_static_schema_only_reads_relevant_values_and_explicit_metadata(schema: SchemaName) -> None:
    data = RecordingMapping({"inventory_hostname": "leaf1", "unrelated": AssertionError("must not load")})
    result = get_validated_python_inventory(data, schema, extra_keys=["inventory_hostname"])
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data) == {"inventory_hostname": "leaf1"}
    assert data.reads == ["inventory_hostname"]


@pytest.mark.parametrize("key", ["fabric_name", "custom_structured_configuration_prefix"])
def test_unsupported_selected_objects_have_structured_input_errors(key: str) -> None:
    result = get_validated_python_inventory({key: object()}, SchemaName.AvdDesign, origin_getter=lambda _: "/vars.yml:2:3")
    assert result.validation_result is None
    assert result.validated_data is None
    assert [(error.path, error.kind) for error in result.input_errors] == [([key], "unsupported_type")]
    assert result.origins


def test_template_exception_propagates_from_selected_value() -> None:
    data = RecordingMapping({"fabric_name": ValueError("template lookup failed")})
    with pytest.raises(ValueError, match="template lookup failed"):
        get_validated_python_inventory(data, SchemaName.AvdDesign)


def test_nested_container_hooks_and_typed_keys_are_preserved() -> None:
    class LazyDict(dict):
        def items(self) -> Iterator:  # pyright: ignore[reportIncompatibleMethodOverride] - Exercise Ansible-style iterator hooks.
            return iter([("name", "Ethernet1"), ("description", 42), ("_extra", {1: "integer", "1": "string"})])

    result = get_validated_python_inventory(
        {"ethernet_interfaces": [LazyDict()], "inventory_hostname": "leaf1"}, SchemaName.EosConfig, extra_keys=["inventory_hostname"]
    )
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert isinstance(result.validated_data, str)
    assert '"_extra":{"1":"integer","1":"string"}' in result.validated_data
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data)["ethernet_interfaces"][0]["description"] == "42"


@pytest.mark.parametrize("value", [[], "text", None])
def test_inventory_requires_a_mapping(value: object) -> None:
    with pytest.raises(TypeError, match="must be mappings"):
        get_validated_python_inventory(value, SchemaName.AvdDesign)  # pyright: ignore[reportArgumentType] - Test the runtime type check.


def test_dynamic_selectors_are_conformed_before_loading_payloads(tmp_path: Path) -> None:
    """An isolated store covers custom dynamic names, defaults and explicit clearing."""
    import json
    import subprocess
    import sys

    from pyavd_utils_gen.schema_store import compile_schema_archive

    schema = tmp_path / "schema.json"
    schema.write_text(
        json.dumps(
            {
                "eos_config": {"type": "dict"},
                "avd_design": {
                    "type": "dict",
                    "allow_other_keys": True,
                    "keys": {
                        "network_services_keys": {
                            "type": "list",
                            "primary_key": "name",
                            "items": {"type": "dict", "keys": {"name": {"type": "str"}}},
                            "default": [{"name": "tenants"}],
                        },
                    },
                    "dynamic_keys": {"network_services_keys.name": {"type": "int"}},
                },
            }
        )
    )
    archive = tmp_path / "schema.rkyv"
    compile_schema_archive(schema, archive)
    code = """
import json, sys
from pyavd_utils.schema_store import init_store_from_file, SchemaName
from pyavd_utils.inventory import get_validated_python_inventory
init_store_from_file(sys.argv[1])
class Raw(dict):
    def __getitem__(self, key):
        if key == 'network_services_keys':
            self.selector_reads += 1
            assert self.selector_reads == 1
        value = super().__getitem__(key)
        if isinstance(value, BaseException):
            raise value
        return value
    def items(self):
        raise AssertionError('root items eagerly resolve all values')
for data, expected in [
    ({'tenants': '7', 'unused': AssertionError('unused')}, {'tenants': 7}),
    ({'network_services_keys': [], 'tenants': AssertionError('disabled')}, {'network_services_keys': []}),
    ({'123': '8', 'network_services_keys': [{'name': 123}], 'tenants': AssertionError('replaced')},
     {'123': 8, 'network_services_keys': [{'name': '123'}]}),
]:
    raw = Raw(data)
    raw.selector_reads = 0
    result = get_validated_python_inventory(raw, SchemaName.AvdDesign)
    assert not result.input_errors
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert isinstance(result.validated_data, str)
    assert json.loads(result.validated_data) == expected, result.validated_data
"""
    subprocess.run([sys.executable, "-c", code, str(archive)], check=True, capture_output=True, text=True)  # noqa: S603


def test_value_origin_does_not_load_unused_key_origin() -> None:
    key = "fabric_name"
    value = []

    def origin_getter(item: object) -> str | None:
        if item is key:
            pytest.fail("key origin is unnecessary when the value has its own origin")
        return "/value.yml:3:5" if item is value else None

    result = get_validated_python_inventory({key: value}, SchemaName.AvdDesign, origin_getter=origin_getter)
    assert result.validated_data is None
    assert result.validation_result is not None
    assert result.validation_result.violations
    assert ([key], "/value.yml:3:5", False) in result.origins


def test_invalid_key_still_captures_key_origin() -> None:
    key = object()
    result = get_validated_python_inventory(
        {"metadata": {key: "payload"}},
        SchemaName.EosConfig,
        extra_keys=["metadata"],
        origin_getter=lambda item: "/key.yml:2:3" if item is key else None,
    )
    assert result.validated_data is None
    assert [(error.path, error.kind) for error in result.input_errors] == [(["metadata", "<key>"], "unsupported_type")]
    assert (["metadata", "<key>"], "/key.yml:2:3", False) in result.origins


def test_standard_findings_include_conversion_errors_and_sources() -> None:
    raw = get_validated_python_inventory({"hostname": object()}, SchemaName.EosConfig, origin_getter=lambda _: "/host.yml:3:5")
    assert raw.validation_result is None
    findings = raw.as_validation_result()
    (violation,) = findings.violations
    assert violation.path == ["hostname"]
    assert violation.message == raw.input_errors[0].message
    assert violation.source == "/host.yml:3:5"
    assert violation.span is None
    assert raw.validation_result is None
    assert raw.input_errors[0].kind == "unsupported_type"


def test_standard_findings_attach_origins_without_mutating_raw_findings() -> None:
    raw = get_validated_python_inventory({"hostname": []}, SchemaName.EosConfig, origin_getter=lambda _: "/host.yml:4:7")
    assert raw.validation_result is not None
    assert raw.validation_result.violations[0].source is None
    findings = raw.as_validation_result()
    assert findings.violations[0].source == "/host.yml:4:7"
    assert findings.violations[0].path == ["hostname"]
    assert raw.validation_result.violations[0].source is None


def test_legacy_origin_survives_builtin_fast_path() -> None:
    class LegacyList(list):
        ansible_pos = ("/legacy.yml", 7, 4)

    raw = get_validated_python_inventory({"hostname": LegacyList(["leaf1"])}, SchemaName.EosConfig)
    (violation,) = raw.as_validation_result().violations
    assert violation.path == ["hostname"]
    assert violation.source == "/legacy.yml:7:4"


def test_callback_origins_apply_to_exact_builtins() -> None:
    raw = get_validated_python_inventory({"hostname": []}, SchemaName.EosConfig, origin_getter=lambda _: "/callback.yml:2:3")
    (violation,) = raw.as_validation_result().violations
    assert violation.source == "/callback.yml:2:3"
