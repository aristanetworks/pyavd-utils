# Copyright (c) 2025-2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
from json import dumps, loads

import pytest

from pyavd_utils.schema_store import SchemaName
from pyavd_utils.validation import get_validated_data


@pytest.mark.usefixtures("init_store")
def test_get_validated_data() -> None:
    coercion_and_validation_result = get_validated_data('{"ethernet_interfaces": [{"name": "Ethernet1", "description": 12345}]}', SchemaName.EosConfig)
    validated_data = coercion_and_validation_result.validated_data
    assert validated_data == ('{"ethernet_interfaces":[{"name":"Ethernet1","description":"12345"}]}')
    validation_result = coercion_and_validation_result.validation_result
    assert len(validation_result.violations) == 0
    assert len(validation_result.deprecations) == 0
    assert len(validation_result.ignored_eos_config_keys) == 0


@pytest.mark.usefixtures("init_store")
def test_get_validated_data_not_ok() -> None:
    expected_violations: list[tuple[list[str], str]] = [
        (["ethernet_interfaces", "0", "unknown"], "Invalid key."),
    ]

    get_validated_data_result = get_validated_data('{"ethernet_interfaces": [{"name": "Ethernet1", "unknown": 12345}]}', SchemaName.EosConfig)
    validated_data = get_validated_data_result.validated_data
    assert validated_data is None

    validation_result = get_validated_data_result.validation_result
    assert len(validation_result.violations) == len(expected_violations)
    for violation in validation_result.violations:
        assert (violation.path, violation.message) in expected_violations, f"Violation not expected: {violation.path}, {violation.message}"

    assert len(validation_result.deprecations) == 0
    assert len(validation_result.ignored_eos_config_keys) == 0


@pytest.mark.usefixtures("init_store")
def test_get_validated_data_with_config() -> None:
    """Test that get_validated_data works with configuration."""
    from pyavd_utils.validation import Configuration

    config = Configuration(warn_eos_config_keys=True)
    result = get_validated_data('{"fabric_name": "TEST_FABRIC", "router_isis": {"instance": "ISIS_TEST"}}', SchemaName.AvdDesign, config)

    # Should have no violations
    assert len(result.validation_result.violations) == 0

    # Should have no deprecations
    assert len(result.validation_result.deprecations) == 0

    # Should have one ignored_eos_config_key
    assert len(result.validation_result.ignored_eos_config_keys) == 1

    # Check the ignored key details
    ignored_key = result.validation_result.ignored_eos_config_keys[0]
    assert ignored_key.path == ["router_isis"]
    assert ignored_key.message == "Ignoring key from the EOS Config schema when validating with the AVD Design schema."

    # Validated data should be present since there are no violations
    assert result.validated_data is not None


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("omit", [None, False, True])
def test_get_validated_data_omit_unknown_root_keys(omit: bool | None) -> None:
    """Root output filtering is opt-in and preserves custom keys, nested data, and warnings."""
    from pyavd_utils.validation import Configuration

    data = {
        "fabric_name": 123,
        "custom_structured_configuration_ethernet_interfaces": [{"name": "Ethernet1", "description": 42, "_metadata": {"keep": True}}],
        "unrelated": {"large": [1, 2, 3]},
        "router_isis": {"instance": "ISIS_TEST"},
    }
    config = Configuration(warn_eos_config_keys=True) if omit is None else Configuration(warn_eos_config_keys=True, omit_unknown_keys_on_root_dict=omit)
    result = get_validated_data(dumps(data), SchemaName.AvdDesign, config)
    expected = {
        **data,
        "fabric_name": "123",
        "custom_structured_configuration_ethernet_interfaces": [{"name": "Ethernet1", "description": "42", "_metadata": {"keep": True}}],
    }
    if omit:
        del expected["unrelated"]
        del expected["router_isis"]
    assert result.validated_data is not None
    assert loads(result.validated_data) == expected
    assert not result.validation_result.violations
    assert len(result.validation_result.ignored_eos_config_keys) == 1
    assert result.validation_result.ignored_eos_config_keys[0].path == ["router_isis"]
