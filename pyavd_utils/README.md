<!--
  ~ Copyright (c) 2026 Arista Networks, Inc.
  ~ Use of this source code is governed by the Apache License 2.0
  ~ that can be found in the LICENSE file.
  -->

# `pyavd_utils` package layout

This package is the Python-facing wrapper around the Rust extension built by
`rust/python-bindings`.

The intended public import surface is the small set of Python wrapper modules:

```python
from pyavd_utils.inventory import AvdDesignInventory
from pyavd_utils.passwords import cbc_encrypt
from pyavd_utils.schema_store import SchemaName, init_store_from_file
from pyavd_utils.validation import validate_json
```

Runtime validation and schema lookup accept `SchemaName` members, such as
`validate_json(data_as_json, SchemaName.EosConfig)`. Import `SchemaName` from
`pyavd_utils.schema_store`; the validation module does not re-export it.
Generation APIs in `pyavd-utils-gen` accept strings independently.

The compiled binding module and its nested modules are implementation details.
They may change without compatibility guarantees.

## Direct Python validation

`get_validated_python_data` accepts Python data directly and returns a JSON
string after coercion and validation, using the same schemas and `Configuration`
as `get_validated_data`. It snapshots supported values into Rust-owned `PyValue`
nodes, then releases the GIL for schema validation and JSON serialization. The
caller's objects are not modified. Input does not need JSON encoding.
`validated_data` has the same JSON string format as `get_validated_data`.

The owned data model, JSON serialization, and schema navigation live in the
`pyvalue` Rust crate. The `validation` crate implements `ValidatableValue` for it;
Python object conversion stays in `python-bindings`. The `schema-merge` and
`avd-inventory` crates use `PyValue` without depending on the Python bindings.

```python
from pyavd_utils.schema_store import SchemaName
from pyavd_utils.validation import get_validated_python_data

# After initializing the schema store:
result = get_validated_python_data(
    {"ethernet_interfaces": [{"name": "Ethernet1", "description": 123}]},
    SchemaName.EosConfig,
)
if result.input_errors:
    for error in result.input_errors:
        print(error.path, error.kind, error.input_type, error.message)
elif result.validation_result is not None and result.validation_result.violations:
    for violation in result.validation_result.violations:
        print(violation.path, violation.message)
else:
    validated = result.validated_data
```

Supported values are `None`, `bool`, arbitrary-size `int`, finite `float`, UTF-8
`str`, `list`, `tuple`, and `dict`, including builtin subclasses. Dictionary
keys retain their types through validation; only string keys match schema keys.
Tuples become lists. Python's configured decimal integer conversion limit applies.
Unsupported values produce structured `PythonInputError`
entries with paths, kinds, types, and messages. Non-finite floats,
invalid strings, cyclic containers, and nesting reaching 128 levels are also
errors. All discovered input errors are reported; schema validation is skipped
and `validation_result` and `validated_data` are `None` if conversion fails.
Schema violations also withhold validated data. Original Python objects and
Ansible provenance are not retained in this initial backend.
Numeric and boolean keys become strings only when encoding the final JSON.
If null or tuple keys remain after validation and omission, JSON serialization
raises `RuntimeError`, matching the YAML backend.

## AVD Design inventories

After initializing the schema store, create an `AvdDesignInventory` for the
build. Call `add_fragment` with the original YAML string, applicable devices,
and merge behavior, in application order. The inventory parses each fragment
in Rust. `resolve` seals the inventory and runs fragment conformance, merging,
and post-merge consistency checks.

`inputs_for_device` encodes one validated result as JSON on request. The merged
values stay in Rust. `validation_issues` returns errors and warnings with the
affected devices, YAML sources, and spans where available. When `add_fragment`
raises `FragmentError`, the exception's `issues` use the same format.

## Deferred Python inventories

`pyavd_utils.inventory.get_validated_python_inventory` retains a raw Python mapping
until the native inventory requests values with a schema. For AVD Design, the
inventory loads and conforms selector roots first, prepares the effective root
resolver, then loads the relevant static, dynamic and custom-prefix roots into
owned `PyValue`. It reuses the loaded selectors. Unrelated root values are never
accessed, so lazy Ansible values are templated only when selected. Nested selected
containers are converted in full.

```python
from pyavd_utils.inventory import get_validated_python_inventory
from pyavd_utils.schema_store import SchemaName

# After initializing the schema store in this process:
result = get_validated_python_inventory(
    hostvars,
    SchemaName.AvdDesign,
    origin_getter=origin_getter,
    extra_keys=("inventory_hostname",),
)
validated_json = result.validated_data
```

The result uses the existing `ValidatedPythonDataResult` contract: JSON output,
structured conversion errors, validation diagnostics and optional path origins.
`result.as_validation_result()` returns the standard findings model, adding input
conversion errors as violations and joining captured sources to diagnostic paths.
The raw result remains unchanged. PyAVD uses this adapter for its public APIs.
`origin_getter` receives original Python objects and may return their source
information; source strings can include Ansible's path, line and column while
byte spans remain absent. Key origins are looked up only for key conversion
errors or when the value needs a fallback; container origins provide the next
fallback. Original Python templating exceptions propagate.
`extra_keys` explicitly retains caller metadata outside the schema without
validating it as schema input. Unknown schema roots are omitted from output.

Each call builds one native inventory for one device and raw mapping, with one
native validation thread. It fits inside multiprocessing workers: each process
initializes its schema store once, templates and validates locally, then writes
final JSON through the caller's normal file handler. There is no intermediate
snapshot requirement or cross-device sharing in this entry point.

## Runtime structure

The package is built around one compiled extension module:

```text
pyavd_utils/_bindings.cpython-*.so
```

That single shared object contains all Rust-backed Python bindings. This keeps
shared Rust-side process state in one place.

The extension exposes internal PyO3 submodules as attributes:

```python
from pyavd_utils._bindings import _inventory
from pyavd_utils._bindings import _passwords
from pyavd_utils._bindings import _schema_store
from pyavd_utils._bindings import _validation
```

The Python wrapper modules import from those internal modules and re-export the
supported package-level API.

## Stub structure

The `_bindings/` directory is stub-only:

```text
pyavd_utils/_bindings/
  __init__.pyi
  _inventory.pyi
  _passwords.pyi
  _schema_store.pyi
  _validation.pyi
```

There is deliberately no `pyavd_utils/_bindings/__init__.py`. At runtime,
`pyavd_utils._bindings` is the compiled extension module, not a Python package.
Adding a real `__init__.py` would conflict with the extension module name.

The stub-only directory exists so type checkers can understand the nested PyO3
module attributes exposed by the extension. This mirrors the approach used by
projects such as `cryptography`, where a compiled module has a matching `.pyi`
package tree for static analysis.

Because `_bindings` is not a runtime package, this import form is not supported:

```python
from pyavd_utils._bindings._passwords import cbc_encrypt
```

Use attribute-module imports internally instead:

```python
from pyavd_utils._bindings import _passwords
```

External callers should use the public wrapper modules.

## Resolved root keys

Pass a validation result's `resolved_root_keys` to `get_schema_info` to look up
paths under dynamic keys and custom structured configuration keys in AVD Design:

```python
from pyavd_utils.schema_store import SchemaName, get_schema_info
from pyavd_utils.validation import validate_json

# After initializing the schema store:
result = validate_json(
    '{"network_services_keys": [{"name": "corporate"}], "corporate": []}',
    SchemaName.AvdDesign,
)
info = get_schema_info(SchemaName.AvdDesign, ["corporate"], resolved_root_keys=result.resolved_root_keys)
```

AVD Design always returns a `ResolvedRootKeys` object, including when no keys match.
Other schemas return `None`. For type annotations, import `ResolvedRootKeys` from
`pyavd_utils.schema_store`.

The object includes only dynamic and custom structured configuration keys present in
the validated document, including keys whose values fail validation. Use it with the same
schema that produced it.
Static keys always take precedence. Without `resolved_root_keys`, `get_schema_info` lookup uses schema defaults,
except those for `node_type_keys`, `connected_endpoints_keys`, and `network_services_keys`.

## Documentation sources

There are two places where documentation can appear:

- Rust doc comments on `#[pyo3::pymodule]`, `#[pyfunction]`, and `#[pyclass]`
  items can become runtime `__doc__` text used by `help()` and interactive
  inspection.
- `.pyi` docstrings are used by Python type checkers and many LSP/editor hover
  experiences.

For now these docs are maintained manually. That means runtime docs and editor
docs can drift if both are edited independently. Keep this in mind when changing
signatures, behavior, or error messages.

Long term, generating stubs or docs from one source of truth would be better.
Until then, keep the `.pyi` files aligned with the Rust bindings and public
Python wrappers.
