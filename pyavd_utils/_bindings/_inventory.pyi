# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
# ruff: noqa: PYI021
from collections.abc import Callable, Mapping, Sequence
from typing import Literal

from pyavd_utils.schema_store import SchemaName as _SchemaName
from pyavd_utils.validation import Configuration as _Configuration
from pyavd_utils.validation import SourceSpan as _SourceSpan
from pyavd_utils.validation import ValidatedPythonDataResult as _ValidatedPythonDataResult

class FragmentError(ValueError):
    """A fragment could not be parsed or did not contain a single mapping."""

    issues: list[ValidationIssue]
    """Issues that prevented adding the fragment."""

class ValidationIssue:
    """One input issue and the devices it affects."""

    severity: Literal["error", "warning"]
    kind: Literal["invalid_input", "deprecation", "ignored_eos_config_key", "internal"]
    devices: list[str]
    path: list[str]
    message: str
    source: str | None
    span: _SourceSpan | None
    """Byte range in the uncompressed UTF-8 input, when available."""

class AvdDesignInventory:
    """An inventory that owns parsed YAML fragments and validated inputs in Rust."""

    def __init__(self) -> None: ...
    def add_fragment(
        self,
        yaml: str,
        *,
        devices: Sequence[str],
        source: str = "",
        merge_behavior: Literal["replace", "deep_merge_list_replace", "deep_merge_list_append"] = "replace",
    ) -> None:
        """
        Parse one YAML mapping and add it in application order.

        The fragment applies only to the supplied device names. Expand any aliases before calling this method.
        `replace` updates whole root keys. `deep_merge_list_replace` replaces lists. `deep_merge_list_append` merges keyed lists and appends new items.
        Raises `FragmentError` on invalid input and leaves the inventory unchanged.
        """
    def resolve(self, *, configuration: _Configuration | None = None, validation_threads: int | None = None) -> bool:
        """
        Seal the inventory and run conformance, merging, and consistency validation.

        Initialize the process schema store before calling this method. `validation_threads` sets the maximum number of Rust workers.
        `None` uses available parallelism. Returns `False` if any device inputs failed validation.
        """
    def inputs_for_device(self, device: str) -> str | None:
        """
        After resolving, encode one device's validated inputs as JSON.

        Returns `None` for an unknown device or if any validation error blocked the inventory.
        """
    def validation_issues(self) -> list[ValidationIssue]:
        """After resolving, return errors and warnings with their affected devices."""

def get_validated_python_inventory(
    data: Mapping,
    schema_name: _SchemaName,
    configuration: _Configuration | None = None,
    *,
    origin_getter: Callable[[object], object | None] | None = None,
    extra_keys: Sequence[str] = (),
) -> _ValidatedPythonDataResult:
    """
    Resolve one device's raw mapping through an inventory with deferred schema projections.

    Only selector roots are loaded for the first AVD Design pass. The full pass
    loads static, dynamic and custom-prefix inputs using effective selectors.
    Unrelated values are never accessed; extra_keys explicitly carries caller metadata.
    Returns validated JSON and structured diagnostics. Initialize the schema store first.
    """
