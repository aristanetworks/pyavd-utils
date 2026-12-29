# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
# Including docstrings since that is why we want this. Also allowing bad name style to match pyo3 output.
# ruff: noqa: PYI021
from typing import Literal

from pyavd_utils.schema_store import ResolvedRootKeys as _ResolvedRootKeys
from pyavd_utils.schema_store import SchemaName as _SchemaName

class Configuration:
    """Configuration for validation behavior."""

    ignore_required_keys_on_root_dict: bool
    """Ignore required keys on the root dictionary."""

    omit_unknown_keys_on_root_dict: bool
    """Omit unmatched root keys from returned data, retaining resolved static, dynamic, and custom-prefix keys.

    Defaults to False. Nested dictionaries and validation diagnostics are unchanged.
    """

    prevent_unknown_custom_structured_config_keys: bool
    """Reject prefixed AVD Design keys without a matching EOS Config key; allow underscore-prefixed custom variables. Defaults to `False`."""

    return_coercion_infos: bool
    """Return coercion information in the validation result."""

    restrict_null_values: bool
    """Emit type errors for Null values instead of ignoring them."""

    warn_eos_config_keys: bool
    """When validating avd_design, emit warnings for top-level keys that exist in eos_config but not in avd_design."""

    def __init__(
        self,
        *,
        ignore_required_keys_on_root_dict: bool = False,
        omit_unknown_keys_on_root_dict: bool = False,
        prevent_unknown_custom_structured_config_keys: bool = False,
        return_coercion_infos: bool = False,
        restrict_null_values: bool = False,
        warn_eos_config_keys: bool = False,
    ) -> None: ...

class SourceSpan:
    """Zero-based UTF-8 byte range in the original uncompressed input."""

    start: int
    """Inclusive start offset."""
    end: int
    """Exclusive end offset; equal offsets represent a zero-width span."""

class Violation:
    """Input data violates the schema."""

    message: str
    """String detailing the violation."""
    source: str | None
    """Opaque caller-provided source identifier, if available."""
    span: SourceSpan | None
    """Range associated with this finding, if available."""
    path: list[str]
    """Path to the data which the violation concerns."""

class Deprecation:
    """Input data model is deprecated."""

    message: str
    """String detailing the deprecation."""
    source: str | None
    """Opaque caller-provided source identifier, if available."""
    span: SourceSpan | None
    """Range associated with this finding, if available."""
    path: list[str]
    """Path to the data which uses a deprecated data model."""
    removed: bool
    """True when the data model is removed."""
    version: str | None
    """Version where the model will be removed."""
    replacement: str | None
    """New data model to use instead."""
    url: str | None
    """Url where more information can be found."""
    upgrade_handler: str | None
    """Handler to use when upgrading the data model."""

class IgnoredEosConfigKey:
    """EOS Config key found in AVD Design input."""

    message: str
    """String detailing the ignored key."""
    source: str | None
    """Opaque caller-provided source identifier, if available."""
    span: SourceSpan | None
    """Range associated with this finding, if available."""
    path: list[str]
    """Path to the ignored key."""

class ValidationResult:
    """Result of data validation."""

    violations: list[Violation]
    deprecations: list[Deprecation]
    ignored_eos_config_keys: list[IgnoredEosConfigKey]
    @property
    def resolved_root_keys(self) -> _ResolvedRootKeys | None:
        """
        Resolved root keys for use with `schema_store.get_schema_info`.

        Includes dynamic and custom structured configuration keys. AVD Design returns
        this object even when no keys match; other schemas return `None`.
        """

class ValidatedDataResult:
    """Result of data validation including the validated data as JSON."""

    validation_result: ValidationResult
    validated_data: str | None

def validate_json(
    data_as_json: str,
    schema_name: _SchemaName,
    configuration: Configuration | None = None,
) -> ValidationResult:
    """
    Validate data against the selected schema.

    Args:
        data_as_json: Structured data dumped as JSON.
        schema_name: The schema to validate against.
        configuration: Optional configuration for validation behavior.

    Returns:
        ValidationResult holding lists of violations and deprecations.
    """

def get_validated_data(
    data_as_json: str,
    schema_name: _SchemaName,
    configuration: Configuration | None = None,
) -> ValidatedDataResult:
    """
    Validate data against the selected schema and return the data after coercion and validation.

    This returned data is the type-coerced data encoded as JSON, which also contains default values that got inserted during validation.

    Args:
        data_as_json: Structured data dumped as JSON.
        schema_name: The schema to validate against.
        configuration: Optional configuration for validation behavior.

    Returns:
        ValidatedDataResult holding the validated data and the ValidationResult with lists of violations and deprecations.
    """

def validate_json_with_adhoc_schema(
    data_as_json: str,
    schema_as_json: str,
    configuration: Configuration | None = None,
) -> ValidationResult:
    """
    Validate data against an ad hoc dictionary-root schema.

    Root properties such as ``dynamic_keys`` and ``$defs`` are supported. References
    within this document use the schema name ``adhoc``, for example
    ``adhoc#/$defs/value``. The root's ``$id`` is metadata and does not change that name.

    Args:
        data_as_json: Structured data dumped as JSON.
        schema_as_json: A dictionary-root schema dumped as JSON.
        configuration: Optional configuration for validation behavior.

    Returns:
        ValidationResult holding lists of violations and deprecations.
    """

class PythonInputError:
    """A problem converting input data, before schema validation."""

    path: list[str]
    """Dictionary keys and list indices leading to the value; ``<key>`` identifies conversion within a dictionary key."""
    kind: Literal["unsupported_type", "non_finite_float", "invalid_string", "invalid_integer", "recursive_reference", "recursion_limit"]
    input_type: str
    """Qualified Python type name."""
    message: str

class ValidatedPythonDataResult:
    """Conversion errors, schema findings, and validated JSON data."""

    origins: list[tuple[list[str], str, bool]]
    """Path, opaque source, and fallback marker captured while materializing inventory fragments."""
    input_errors: list[PythonInputError]
    """Conversion problems. Any problem prevents schema validation and returning data."""
    validation_result: ValidationResult | None
    """Absent when input conversion failed."""
    validated_data: str | None
    """JSON string, available only when conversion and validation succeeded, as with get_validated_data."""

    def as_validation_result(self) -> ValidationResult:
        """Return standard findings including conversion errors and captured source locations."""

def get_validated_python_data(
    data: object,
    schema_name: _SchemaName,
    configuration: Configuration | None = None,
) -> ValidatedPythonDataResult:
    """
    Validate a snapshot of Python data and return coerced data as a JSON string.

    Accepts None, bool, arbitrary-size int, finite float, UTF-8 str, list, tuple,
    and dict, including subclasses of these builtins. Keys retain their types;
    only strings participate in schema lookup. Tuples become lists.
    Unknown objects, non-finite floats, invalid strings, cycles, and inputs
    reaching 128 levels of nesting are errors.
    Python's configured decimal integer conversion limit applies.
    Retained numeric and boolean keys become JSON object strings only on output.
    Retained null and tuple keys raise RuntimeError during JSON serialization,
    matching the YAML backend; validation may reject or omit them beforehand.
    Repeated references to acyclic containers are allowed. All discovered input
    errors are returned; failed conversion never produces a partial result.

    The input is not modified. Input conversion happens while attached to Python;
    schema validation and JSON serialization run detached. Original Python objects
    and Ansible provenance are not retained in this initial backend.
    """
