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
    assert not inventory.validation_issues()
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

    issue = exc.value.issues[0]
    assert issue.severity == "error"
    assert issue.kind == "invalid_input"
    assert issue.source == "invalid.yml"
    assert issue.devices == ["leaf1"]
    assert issue.span is not None
    assert 0 <= issue.span.start <= issue.span.end <= len(yaml.encode())


def test_inventory_rejects_non_mapping_with_same_issue_type() -> None:
    inventory = AvdDesignInventory()

    with pytest.raises(FragmentError) as exc:
        inventory.add_fragment("[1, 2]", devices=["leaf1", "leaf1", "leaf2"])

    (issue,) = exc.value.issues
    assert issue.severity == "error"
    assert issue.devices == ["leaf1", "leaf2"]
    assert "expected a mapping root" in issue.message
    assert issue.source is None
    assert issue.span is None


@pytest.mark.usefixtures("init_store")
def test_inventory_conformance_reports_the_original_yaml_and_devices() -> None:
    inventory = AvdDesignInventory()
    yaml = 'custom_structured_configuration_ethernet_interfaces: [{name: Ethernet1, description: ["bad"]}]'
    inventory.add_fragment(yaml, devices=["leaf1", "leaf2"], source="shared.yml")
    inventory.add_fragment("fabric_name: FABRIC", devices=["leaf3"], source="leaf3.yml")

    assert not inventory.resolve(configuration=Configuration(ignore_required_keys_on_root_dict=True))
    (issue,) = inventory.validation_issues()
    assert issue.severity == "error"
    assert issue.kind == "invalid_input"
    assert issue.source == "shared.yml"
    assert issue.devices == ["leaf1", "leaf2"]
    assert issue.path == ["custom_structured_configuration_ethernet_interfaces", "0", "description"]
    assert issue.span is not None
    assert yaml.encode()[issue.span.start : issue.span.end] == b'["bad"]'
    assert inventory.inputs_for_device("leaf3") is None


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("has_error", [False, True])
def test_inventory_reports_warnings_and_groups_shared_errors(has_error: bool) -> None:
    inventory = AvdDesignInventory()
    inventory.add_fragment("fabric_name: FABRIC\nrouter_isis: {instance: FABRIC}", devices=["leaf1"], source="leaf1.yml")
    if has_error:
        inventory.add_fragment("{}", devices=["leaf2", "leaf3"], source="shared.yml")

    assert inventory.resolve(configuration=Configuration(warn_eos_config_keys=True)) is not has_error
    issues = inventory.validation_issues()
    (warning,) = [issue for issue in issues if issue.severity == "warning"]
    assert warning.kind == "ignored_eos_config_key"
    assert warning.path == ["router_isis"]
    assert warning.devices == ["leaf1"]
    assert warning.source == "leaf1.yml"
    errors = [issue for issue in issues if issue.severity == "error"]
    if has_error:
        (error,) = errors
        assert error.path == []
        assert "fabric_name" in error.message
        assert error.devices == ["leaf2", "leaf3"]
        assert inventory.inputs_for_device("leaf1") is None
        assert inventory.inputs_for_device("leaf2") is None
    else:
        assert not errors
        assert inventory.inputs_for_device("leaf1") is not None
