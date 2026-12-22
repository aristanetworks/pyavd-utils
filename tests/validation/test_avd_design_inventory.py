# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.

from json import loads

import pytest

from pyavd_utils.inventory import AvdDesignInventory, FragmentError
from pyavd_utils.validation import Configuration


@pytest.mark.usefixtures("init_store")
def test_inventory_resolves_yaml_with_an_effective_custom_prefix() -> None:
    inventory = AvdDesignInventory()
    inventory.add_fragment(
        "site_ethernet_interfaces: [{name: Ethernet1, description: 42}]",
        devices=["leaf1", "leaf2"],
        source="base.yml",
    )
    inventory.add_fragment(
        "fabric_name: FABRIC\ncustom_structured_configuration_prefix: [site_]",
        devices=["leaf1", "leaf2"],
        source="selectors.yml",
    )
    inventory.add_fragment(
        "site_ethernet_interfaces: [{name: Ethernet2}]",
        devices=["leaf2"],
        source="leaf2.yml",
        merge_behavior="deep_merge_list_append",
    )

    assert inventory.resolve(validation_threads=2)
    assert not inventory.fragment_diagnostics()
    leaf1 = inventory.inputs_for_device("leaf1")
    leaf2 = inventory.inputs_for_device("leaf2")
    assert leaf1 is not None
    assert leaf2 is not None
    assert loads(leaf1)["site_ethernet_interfaces"] == [{"name": "Ethernet1", "description": "42"}]
    assert loads(leaf2)["site_ethernet_interfaces"] == [{"name": "Ethernet1", "description": "42"}, {"name": "Ethernet2"}]
    assert inventory.inputs_for_device("absent") is None

    with pytest.raises(RuntimeError, match="already been resolved"):
        inventory.add_fragment("{}", devices=["leaf1"])


def test_inventory_yaml_parse_failure_has_source_span() -> None:
    inventory = AvdDesignInventory()
    yaml = 'fabric_name: "missing end'

    with pytest.raises(FragmentError) as exc:
        inventory.add_fragment(yaml, devices=["leaf1"], source="invalid.yml")

    assert exc.value.source == "invalid.yml"
    violation = exc.value.violations[0]
    assert violation.span is not None
    assert 0 <= violation.span.start <= violation.span.end <= len(yaml.encode())


@pytest.mark.usefixtures("init_store")
def test_inventory_conformance_reports_the_original_yaml_and_devices() -> None:
    inventory = AvdDesignInventory()
    yaml = 'custom_structured_configuration_ethernet_interfaces: [{name: Ethernet1, description: ["bad"]}]'
    inventory.add_fragment(yaml, devices=["leaf1", "leaf2"], source="shared.yml")
    inventory.add_fragment("fabric_name: FABRIC", devices=["leaf3"], source="leaf3.yml")

    assert not inventory.resolve(configuration=Configuration(ignore_required_keys_on_root_dict=True))
    (diagnostic,) = inventory.fragment_diagnostics()
    assert diagnostic.source == "shared.yml"
    assert diagnostic.devices == ["leaf1", "leaf2"]
    assert diagnostic.stage == "full"
    (violation,) = diagnostic.result.violations
    assert violation.path == ["custom_structured_configuration_ethernet_interfaces", "0", "description"]
    assert violation.span is not None
    assert yaml.encode()[violation.span.start : violation.span.end] == b'["bad"]'
    assert inventory.consistency_for_device("leaf1") is None
    assert inventory.inputs_for_device("leaf3") is None


@pytest.mark.usefixtures("init_store")
def test_inventory_consistency_errors_block_all_device_inputs() -> None:
    inventory = AvdDesignInventory()
    inventory.add_fragment("fabric_name: FABRIC", devices=["leaf1"], source="leaf1.yml")
    inventory.add_fragment("{}", devices=["leaf2"], source="leaf2.yml")

    assert not inventory.resolve()
    assert not inventory.fragment_diagnostics()
    findings = inventory.consistency_for_device("leaf2")
    assert findings is not None
    (violation,) = findings.violations
    assert violation.path == []
    assert "fabric_name" in violation.message
    assert inventory.inputs_for_device("leaf1") is None
    assert inventory.inputs_for_device("leaf2") is None
