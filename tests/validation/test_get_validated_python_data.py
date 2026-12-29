# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
from copy import deepcopy
from datetime import date
from decimal import Decimal
from json import dumps, loads
from pathlib import Path

import pytest

from pyavd_utils.schema_store import SchemaName, get_schema_info
from pyavd_utils.validation import Configuration, get_validated_data, get_validated_python_data


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize(
    ("data", "schema_name", "configuration"),
    [
        ({"ethernet_interfaces": [{"name": "Ethernet1", "description": 12345}]}, SchemaName.EosConfig, None),
        ({"ethernet_interfaces": [{"name": "Ethernet1", "unknown": 12345}]}, SchemaName.EosConfig, None),
        ({"ethernet_interfaces": [{"name": "Ethernet1"}, {"name": "Ethernet1"}, {}]}, SchemaName.EosConfig, None),
        ({"accounting": {"type": "start-stop", "legacy_group": "old"}}, SchemaName.CvDeploy, None),
        ({"interface_profiles": [{"name": "profile", "commands": [1, True, 1.0, -0.0, 1e30]}]}, SchemaName.CvDeploy, None),
        ({"fabric_name": 123, "router_isis": {"instance": "TEST"}}, SchemaName.AvdDesign, Configuration(warn_eos_config_keys=True)),
        (
            {"fabric_name": "TEST", "custom_structured_configuration_ethernet_interfaces": [{"name": "Ethernet1", "description": 42}], "other": [1]},
            SchemaName.AvdDesign,
            Configuration(omit_unknown_keys_on_root_dict=True),
        ),
        ({"fabric_name": "TEST", "other": {"a": None, "b": False, "c": [1, "é", {"d": 1.25}]}}, SchemaName.AvdDesign, None),
        ({"fabric_name": "TEST", "fabric_numbering": None}, SchemaName.AvdDesign, Configuration(restrict_null_values=True)),
    ],
)
def test_matches_json_validation(data: object, schema_name: SchemaName, configuration: Configuration | None) -> None:
    """The direct backend preserves the existing validation, coercion, and defaults contract."""
    original = deepcopy(data)
    expected = get_validated_data(dumps(data), schema_name, configuration)
    result = get_validated_python_data(data, schema_name, configuration)
    assert not result.input_errors
    assert result.validation_result is not None
    assert result.validated_data == expected.validated_data
    for attribute in ("violations", "deprecations", "ignored_eos_config_keys"):
        actual = [(issue.path, issue.message, issue.source, issue.span) for issue in getattr(result.validation_result, attribute)]
        reference = [(issue.path, issue.message, issue.source, issue.span) for issue in getattr(expected.validation_result, attribute)]
        assert actual == reference
    assert data == original


@pytest.mark.usefixtures("init_store")
def test_custom_keys_and_returned_resolver() -> None:
    data = {"fabric_name": "TEST", "custom_structured_configuration_ethernet_interfaces": [{"name": "Ethernet1", "description": 123}]}
    result = get_validated_python_data(data, SchemaName.AvdDesign)
    assert not result.input_errors
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data)["custom_structured_configuration_ethernet_interfaces"][0]["description"] == "123"
    assert (
        get_schema_info(
            SchemaName.AvdDesign, ["custom_structured_configuration_ethernet_interfaces"], resolved_root_keys=result.validation_result.resolved_root_keys
        )
        is not None
    )


@pytest.mark.parametrize("value", [object(), b"bytes", {1, 2}, Decimal("1.5"), Path("example"), date(2026, 1, 1)])
def test_unsupported_values_are_structured_errors(value: object) -> None:
    result = get_validated_python_data({"outer": [value]}, SchemaName.EosConfig)
    assert result.validated_data is None
    assert result.validation_result is None
    assert len(result.input_errors) == 1
    error = result.input_errors[0]
    assert error.path == ["outer", "0"]
    assert error.kind == "unsupported_type"
    assert error.input_type.endswith(type(value).__name__)
    assert error.message


def test_collects_errors_without_partial_output() -> None:
    result = get_validated_python_data({"first": object(), "nested": [{object(): "bad key"}, float("nan")], "last": object()}, SchemaName.EosConfig)
    assert [(error.path, error.kind) for error in result.input_errors] == [
        (["first"], "unsupported_type"),
        (["nested", "0", "<key>"], "unsupported_type"),
        (["nested", "1"], "non_finite_float"),
        (["last"], "unsupported_type"),
    ]
    assert result.validation_result is None
    assert result.validated_data is None


@pytest.mark.parametrize("value", [float("nan"), float("inf"), float("-inf")])
def test_non_finite_floats(value: float) -> None:
    result = get_validated_python_data(value, SchemaName.EosConfig)
    assert result.input_errors[0].kind == "non_finite_float"
    assert result.input_errors[0].path == []


@pytest.mark.parametrize("value", ["\ud800", {"\udfff": "value"}])
def test_invalid_unicode(value: object) -> None:
    result = get_validated_python_data(value, SchemaName.EosConfig)
    assert result.input_errors[0].kind == "invalid_string"
    assert result.validation_result is None


@pytest.mark.parametrize("container", ["dict", "list"])
def test_recursive_containers(container: str) -> None:
    data: object
    if container == "dict":
        data = {}
        data["self"] = data
        path = ["self"]
    else:
        data = []
        data.append(data)
        path = ["0"]
    result = get_validated_python_data(data, SchemaName.EosConfig)
    assert result.validation_result is None
    assert [(error.path, error.kind) for error in result.input_errors] == [(path, "recursive_reference")]


def test_nesting_limit() -> None:
    data: object = None
    for _ in range(130):
        data = [data]
    result = get_validated_python_data(data, SchemaName.EosConfig)
    assert result.input_errors[0].kind == "recursion_limit"
    assert len(result.input_errors[0].path) == 128


@pytest.mark.usefixtures("init_store")
def test_repeated_references_are_not_cycles_and_output_is_independent() -> None:
    shared = {"value": [1, True, None]}
    data = {"first": shared, "second": shared}
    result = get_validated_python_data(data, SchemaName.CvDeploy)
    assert not result.input_errors
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert isinstance(result.validated_data, str)
    validated = loads(result.validated_data)
    assert validated == data
    validated["first"]["value"].append(2)
    assert shared["value"] == [1, True, None]
    assert validated["second"]["value"] == [1, True, None]


@pytest.mark.usefixtures("init_store")
def test_tuples_and_builtin_subclasses() -> None:
    string_methods: list[str] = []

    class Text(str):
        __slots__ = ()

    class Integer(int):
        def __str__(self) -> str:
            string_methods.append("__str__")
            return "not an integer"

        def __repr__(self) -> str:
            string_methods.append("__repr__")
            return "not an integer"

    class Sequence(list):
        pass

    data = {Text("custom"): Sequence([Text("value"), Integer(42), Integer(10**100), (1, 2)])}
    result = get_validated_python_data(data, SchemaName.CvDeploy)
    assert not result.input_errors
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data) == {"custom": ["value", 42, 10**100, [1, 2]]}
    assert not string_methods


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("integer", [-(2**1000), -(2**63) - 1, -(2**63), 2**63 - 1, 2**63, 2**64, 2**1000])
def test_arbitrary_precision_integer_round_trip(integer: int) -> None:
    result = get_validated_python_data({"custom": integer}, SchemaName.CvDeploy)
    assert not result.input_errors
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data) == {"custom": integer}
    assert result.validated_data == f'{{"custom":{integer}}}'


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("integer", [-(2**1000), 2**63, 2**1000])
def test_large_integer_to_string(integer: int) -> None:
    result = get_validated_python_data({"ethernet_interfaces": [{"name": "Ethernet1", "description": integer}]}, SchemaName.EosConfig)
    assert not result.input_errors
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data) == {"ethernet_interfaces": [{"name": "Ethernet1", "description": str(integer)}]}


def test_does_not_stringify_unknown_objects() -> None:
    stringified: list[str] = []

    class NoString:
        def __str__(self) -> str:
            stringified.append("__str__")
            return "unsupported object"

        __repr__ = __str__

    result = get_validated_python_data(NoString(), SchemaName.CvDeploy)
    assert result.input_errors[0].kind == "unsupported_type"
    assert not stringified


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("data", [None, True, 42, "text", []])
def test_supported_non_mapping_roots_reach_schema_validation(data: object) -> None:
    result = get_validated_python_data(data, SchemaName.EosConfig, Configuration(restrict_null_values=True))
    assert not result.input_errors
    assert result.validation_result is not None
    assert result.validation_result.violations
    assert result.validated_data is None


def test_integer_decimal_conversion_limit_is_a_structured_error() -> None:
    import sys

    limit = sys.get_int_max_str_digits()
    if not limit:
        pytest.skip("Python's integer conversion limit is disabled.")
    result = get_validated_python_data({"custom": 10**limit}, SchemaName.CvDeploy)
    assert result.validation_result is None
    assert [(error.path, error.kind) for error in result.input_errors] == [(["custom"], "invalid_integer")]


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("key", [123, True, 1.5, -(2**1000), 2**1000])
def test_scalar_non_string_keys_are_validated_and_encoded_as_json(key: float) -> None:
    result = get_validated_python_data({key: "value"}, SchemaName.CvDeploy)
    assert not result.input_errors
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert isinstance(result.validated_data, str)
    assert loads(result.validated_data) == loads(dumps({key: "value"}))


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize(("key", "path"), [(123, "123"), (True, "true"), (None, "null"), ((1, 2), "<complex key>")])
def test_non_string_keys_reach_schema_validation(key: object, path: str) -> None:
    result = get_validated_python_data({key: "value"}, SchemaName.EosConfig)
    assert not result.input_errors
    assert result.validation_result is not None
    assert [violation.path for violation in result.validation_result.violations] == [[path]]
    assert result.validated_data is None


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("key", [None, (1, 2)])
def test_non_json_keys_can_be_omitted_before_serialization(key: object) -> None:
    result = get_validated_python_data({key: "value"}, SchemaName.CvDeploy, Configuration(omit_unknown_keys_on_root_dict=True))
    assert not result.input_errors
    assert result.validation_result is not None
    assert not result.validation_result.violations
    assert result.validated_data == "{}"


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("key", [None, (1, 2)])
def test_retained_non_json_keys_fail_only_at_serialization(key: object) -> None:
    with pytest.raises(RuntimeError, match="Invalid JSON in coerced data: key must be a string"):
        get_validated_python_data({key: "value"}, SchemaName.CvDeploy)


def test_unsupported_values_inside_tuple_keys_are_input_errors() -> None:
    result = get_validated_python_data({(object(),): "value"}, SchemaName.CvDeploy)
    assert [(error.path, error.kind) for error in result.input_errors] == [(["<key>", "0"], "unsupported_type")]


def test_conversion_errors_can_be_returned_as_standard_findings() -> None:
    raw = get_validated_python_data(object(), SchemaName.EosConfig)
    assert raw.validation_result is None
    (violation,) = raw.as_validation_result().violations
    assert violation.path == []
    assert violation.message == raw.input_errors[0].message
    assert violation.source is None
    assert violation.span is None
    assert raw.validation_result is None
