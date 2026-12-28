# Copyright (c) 2025-2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
import pickle
from collections.abc import Callable
from json import dumps

import pytest

from pyavd_utils.schema_store import ResolvedRootKeys, SchemaName
from pyavd_utils.validation import (
    ValidationError,
    ValidationInvalidAdhocSchemaJsonError,
    ValidationInvalidJsonDataError,
    ValidationInvalidSchemaNameError,
    ValidationStoreAlreadyInitializedError,
    ValidationStoreLoadError,
    ValidationStoreLoadIoError,
    ValidationStoreNotInitializedError,
    get_validated_data,
    validate_json,
    validate_json_with_adhoc_schema,
)


def test_validation_error_hierarchy() -> None:
    """Test that validation errors inherit from the validation base error."""
    assert issubclass(ValidationInvalidAdhocSchemaJsonError, ValidationError)
    assert issubclass(ValidationInvalidJsonDataError, ValidationError)
    assert issubclass(ValidationInvalidSchemaNameError, ValidationError)
    assert issubclass(ValidationStoreAlreadyInitializedError, ValidationError)
    assert issubclass(ValidationStoreLoadError, ValidationError)
    assert issubclass(ValidationStoreLoadIoError, ValidationStoreLoadError)
    assert issubclass(ValidationStoreNotInitializedError, ValidationError)


def test_validation_error_module_and_pickle() -> None:
    """Test that validation errors have the public Python module path and can be pickled."""
    err = ValidationInvalidJsonDataError("boom")

    assert ValidationInvalidJsonDataError.__module__ == "pyavd_utils.validation"
    unpickled = pickle.loads(pickle.dumps(err))  # noqa: S301
    assert type(unpickled) is ValidationInvalidJsonDataError
    assert str(unpickled) == "boom"


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize(
    ("schema_name", "key", "prefixes"),
    [
        (SchemaName.EosConfig, "ethernet_interfaces", None),
        (SchemaName.AvdDesign, "custom_structured_configuration_ethernet_interfaces", None),
        (SchemaName.AvdDesign, "123ethernet_interfaces", [123]),
        (SchemaName.AvdDesign, "custom_structured_configuration_ethernet_interfaces", ["custom_", "custom_structured_configuration_"]),
    ],
)
def test_validate_json(schema_name: SchemaName, key: str, prefixes: list[str | int] | None) -> None:
    expected_violations: list[tuple[list[str], str]] = [
        ([key, "2"], "Missing the required key 'name'."),
        ([key, "0", "name"], f"The value is not unique among similar items. Conflicting item: {key}[1].name"),
        ([key, "1", "name"], f"The value is not unique among similar items. Conflicting item: {key}[0].name"),
    ]
    data: dict[str, object] = {key: [{"name": "Ethernet1", "description": 12345}, {"name": "Ethernet1"}, {}]}
    if schema_name == SchemaName.AvdDesign:
        data["fabric_name"] = "TEST"
    if prefixes is not None:
        data["custom_structured_configuration_prefix"] = prefixes
    validation_result = validate_json(dumps(data), schema_name)

    if schema_name == SchemaName.AvdDesign:
        assert isinstance(validation_result.resolved_root_keys, ResolvedRootKeys)
    else:
        assert validation_result.resolved_root_keys is None
    assert len(validation_result.violations) == len(expected_violations)
    for violation in validation_result.violations:
        assert (violation.path, violation.message) in expected_violations, f"Error not expected: {violation.path}, {violation.message}"

    assert len(validation_result.deprecations) == 0
    assert len(validation_result.ignored_eos_config_keys) == 0


@pytest.mark.usefixtures("init_store")
def test_validate_json_invalid_schema_name_error() -> None:
    with pytest.raises(ValidationInvalidSchemaNameError, match="Schema name 'eos_designs_facts_protocol' not found"):
        validate_json("{}", SchemaName.EosDesignsFactsProtocol)


@pytest.mark.usefixtures("init_store")
def test_validate_json_invalid_json_data_error() -> None:
    with pytest.raises(ValidationInvalidJsonDataError, match="Invalid JSON in data"):
        validate_json("invalid_json", SchemaName.EosConfig)


@pytest.mark.usefixtures("init_store")
def test_validate_json_with_adhoc_schema() -> None:
    validation_result = validate_json_with_adhoc_schema('{"value": 1234}', '{"type": "dict", "keys": {"value": {"type": "int", "max": 1233}}}')

    assert len(validation_result.violations) == 1
    assert validation_result.violations[0].path == ["value"]
    assert validation_result.violations[0].message == "The value '1234' is above the maximum allowed '1233'."
    assert len(validation_result.deprecations) == 0
    assert len(validation_result.ignored_eos_config_keys) == 0


def test_validate_json_with_adhoc_schema_root_properties() -> None:
    """Resolve root definitions while keeping dynamic keys scoped to AVD Design."""
    schema = {
        "type": "dict",
        "$id": "adhoc",
        "$schema": "avd_meta_schema",
        "$defs": {"value": {"type": "int", "max": 1233}},
        "keys": {
            "node_type_keys": {"type": "list", "items": {"type": "dict", "keys": {"key": {"type": "str"}}}},
            "value": {"type": "int", "$ref": "cv_deploy#/$defs/value"},
        },
        "dynamic_keys": {"node_type_keys.key": {"type": "int", "$ref": "cv_deploy#/$defs/value"}},
    }

    result = validate_json_with_adhoc_schema(dumps({"node_type_keys": [{"key": "dynamic"}], "value": 1234, "dynamic": 1234}), dumps(schema))

    assert len(result.violations) == 2
    assert {(tuple(violation.path), violation.message) for violation in result.violations} == {
        (("value",), "The value '1234' is above the maximum allowed '1233'."),
        (("dynamic",), "Invalid key."),
    }
    assert not result.deprecations
    assert not result.ignored_eos_config_keys
    assert result.resolved_root_keys is None


def test_validate_json_with_adhoc_schema_rejects_unsupported_dynamic_key_source() -> None:
    schema = {"type": "dict", "dynamic_keys": {"unsupported": {"type": "str"}}}
    with pytest.raises(ValidationInvalidAdhocSchemaJsonError, match="unsupported"):
        validate_json_with_adhoc_schema("{}", dumps(schema))


@pytest.mark.usefixtures("init_store")
def test_validate_json_with_dot_wildcard_pattern() -> None:
    validation_result = validate_json_with_adhoc_schema(
        '{"value": "Etherneté"}',
        '{"type": "dict", "keys": {"value": {"type": "str", "pattern": "Ethernet.*"}}}',
    )

    assert len(validation_result.violations) == 0
    assert len(validation_result.deprecations) == 0
    assert len(validation_result.ignored_eos_config_keys) == 0


@pytest.mark.usefixtures("init_store")
def test_validate_json_with_unicode_digit_pattern() -> None:
    validation_result = validate_json_with_adhoc_schema(
        '{"value": "١٢٣"}',
        r'{"type": "dict", "keys": {"value": {"type": "str", "pattern": "\\d+"}}}',
    )

    assert len(validation_result.violations) == 0
    assert len(validation_result.deprecations) == 0
    assert len(validation_result.ignored_eos_config_keys) == 0


@pytest.mark.usefixtures("init_store")
def test_validate_json_with_adhoc_schema_invalid_json() -> None:
    with pytest.raises(ValidationInvalidJsonDataError, match="Invalid JSON in data"):
        validate_json_with_adhoc_schema("invalid_json", '{"type": "dict"}')


@pytest.mark.usefixtures("init_store")
def test_validate_json_with_adhoc_schema_invalid_schema() -> None:
    with pytest.raises(ValidationInvalidAdhocSchemaJsonError, match="Invalid JSON in adhoc schema"):
        validate_json_with_adhoc_schema("{}", '{"tpe": "dict"}')


@pytest.mark.usefixtures("init_store")
def test_validate_json_with_adhoc_schema_rejects_scalar_root() -> None:
    with pytest.raises(ValidationInvalidAdhocSchemaJsonError, match="requires a dictionary root"):
        validate_json_with_adhoc_schema('"value"', '{"type": "str"}')


@pytest.mark.usefixtures("init_store")
def test_validate_json_with_ignored_eos_config_key() -> None:
    """Test that eos_config keys are ignored when validating avd_design."""
    from pyavd_utils.validation import Configuration

    # router_isis is a key from eos_config that should be ignored when validating avd_design
    config = Configuration(warn_eos_config_keys=True)
    validation_result = validate_json('{"fabric_name": "TEST_FABRIC", "router_isis": {"instance": "ISIS_TEST"}}', SchemaName.AvdDesign, config)

    # Should have no violations
    assert len(validation_result.violations) == 0, f"Unexpected violations: {[(v.path, v.message) for v in validation_result.violations]}"

    # Should have no deprecations
    assert len(validation_result.deprecations) == 0

    # Should have one ignored_eos_config_key
    assert len(validation_result.ignored_eos_config_keys) == 1

    # Check the ignored key details
    ignored_key = validation_result.ignored_eos_config_keys[0]
    assert ignored_key.path == ["router_isis"]
    assert ignored_key.message == "Ignoring key from the EOS Config schema when validating with the AVD Design schema."


@pytest.mark.usefixtures("init_store")
def test_validate_json_without_config_no_warning() -> None:
    """Test that without configuration, no warnings are emitted for eos_config keys."""
    # router_isis is a key from eos_config
    validation_result = validate_json('{"fabric_name": "TEST_FABRIC", "router_isis": {"instance": "ISIS_TEST"}}', SchemaName.AvdDesign)

    # Should have no violations
    assert len(validation_result.violations) == 0, f"Unexpected violations: {[(v.path, v.message) for v in validation_result.violations]}"

    # Should have no deprecations
    assert len(validation_result.deprecations) == 0

    # Should have NO ignored_eos_config_key warnings (because warn_eos_config_keys is False by default)
    assert len(validation_result.ignored_eos_config_keys) == 0


@pytest.mark.usefixtures("init_store")
def test_validate_json_with_eos_cli_config_gen_role_keys_no_warning() -> None:
    """Test that special eos_cli_config_gen role keys are silently ignored without warnings."""
    from pyavd_utils.validation import Configuration

    # These special keys should be ignored
    config = Configuration(warn_eos_config_keys=True)
    json_as_str = (
        '{"fabric_name": "TEST_FABRIC", '
        '"eos_cli_config_gen_validate_inputs_batch_size": 10,'
        '"avd_structured_config_file_format": "yaml",'
        '"custom_templates": "templates",'
        '"eos_cli_config_gen_keep_tmp_files": true,'
        '"eos_cli_config_gen_tmp_dir": "my_custom_tmp_dir",'
        '"eos_cli_config_gen_configuration": "config",'
        '"eos_cli_config_gen_documentation": "docs",'
        '"read_structured_config_from_file": "file"}'
    )
    validation_result = validate_json(json_as_str, SchemaName.AvdDesign, config)

    # Should have no violations
    assert len(validation_result.violations) == 0, f"Unexpected violations: {[(v.path, v.message) for v in validation_result.violations]}"

    # Should have no deprecations
    assert len(validation_result.deprecations) == 0

    # Should have NO ignored_eos_config_key warnings - these special keys are silently ignored
    assert len(validation_result.ignored_eos_config_keys) == 0


@pytest.mark.usefixtures("init_store")
def test_configuration_fields_are_writable() -> None:
    """Test that Configuration fields can be read and written."""
    from pyavd_utils.validation import Configuration

    config = Configuration()

    # Test initial values (all should be False by default)
    assert config.omit_unknown_keys_on_root_dict is False
    assert config.ignore_required_keys_on_root_dict is False
    assert config.prevent_unknown_custom_structured_config_keys is False
    assert config.return_coercion_infos is False
    assert config.restrict_null_values is False
    assert config.warn_eos_config_keys is False

    # Test setting values
    config.omit_unknown_keys_on_root_dict = True
    config.ignore_required_keys_on_root_dict = True
    config.prevent_unknown_custom_structured_config_keys = True
    config.return_coercion_infos = True
    config.restrict_null_values = True
    config.warn_eos_config_keys = True

    # Test reading updated values
    assert config.omit_unknown_keys_on_root_dict is True
    assert config.ignore_required_keys_on_root_dict is True
    assert config.prevent_unknown_custom_structured_config_keys is True
    assert config.return_coercion_infos is True
    assert config.restrict_null_values is True
    assert config.warn_eos_config_keys is True


@pytest.mark.parametrize("validate", [validate_json, get_validated_data])
@pytest.mark.parametrize("schema_name", ["eos_config", 0, None])
def test_validation_requires_schema_enum(validate: Callable[[str, SchemaName], object], schema_name: object) -> None:
    with pytest.raises(TypeError, match="SchemaName"):
        validate("{}", schema_name)  # pyright: ignore[reportArgumentType]
