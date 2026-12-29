<!--
  ~ Copyright (c) 2026 Arista Networks, Inc.
  ~ Use of this source code is governed by the Apache License 2.0
  ~ that can be found in the LICENSE file.
  -->

# validation

Validate JSON or YAML against compiled AVD schemas and optionally coerce values
to their schema types. Validation reports errors, warnings, and informational
diagnostics. YAML diagnostics can include source names and spans.

## Choose an entrypoint

| Input | Rust entrypoint |
| --- | --- |
| JSON or YAML text | `StoreValidateInput::validate_json` or `StoreValidateInput::validate_yaml` |
| An already parsed value | `StoreValidate::validate_value` |
| A parsed value that may be incomplete, such as an inventory fragment | `validate_conformance` with a `SchemaView` |

The `StoreValidate` and `StoreValidateInput` methods run conformance and
consistency checks in one traversal. The text entrypoints also report parser
diagnostics separately from schema validation results. Use
`validate_yaml_with_source` to attach a source name to YAML diagnostics.

`validate_conformance` checks supplied fields: types, allowed keys, duplicate
mapping keys, scalar constraints, deprecation and removal rules, and primary-key
integrity. It defers ordinary required fields, list bounds, additional
`unique_keys`, and conflicts between deprecated keys and their replacements.

Primary keys must be present and non-null in both modes, and
`allow_duplicate_primary_key` controls whether they must be unique. The duplicate
check runs before schema coercion, so it can miss values that become equal only
after coercion. The `restrict_null_values` option rejects explicit nulls
independently of requiredness. Validation does not insert defaults.

Use `validate_consistency_with_root_key_resolver` on merged, conforming AVD Design
inputs under the same resolver and validation policy. It checks required fields,
collection bounds and uniqueness, and deprecated/replacement coexistence, and
returns diagnostics without producing another value tree.

## Coerced output

- Combined Rust validation skips building output unless
  `Configuration::return_coerced_data` is enabled. When enabled,
  `ValidationOutput::coerced` can be present even if `result.errors` is nonempty.
- `validate_conformance` always requests coerced output and returns it only when
  there are no validation errors.
- Python's `get_validated_data` returns `None` for `validated_data` when validation
  reports errors.

For an AVD Design selector projection, pass `SchemaView::Dict(root.selector_dict())`
to `validate_conformance` with `omit_unknown_keys_on_root_dict` enabled. This
validates the dynamic-key and prefix selectors and omits unrelated root fields
from the output.

## Benchmarks

From the repository root:

```bash
cargo bench --locked -p validation --all-features
```

The performance suite uses the small schema fixture at
[`tests/schemas/schemas.json`](../../tests/schemas/schemas.json). It compares
string descriptions with numeric descriptions that require coercion and checks
both output and diagnostic counts.

The regex suite covers matching and nonmatching values for simple patterns and
lookaheads. Cold cases use a fresh store and exclude compilation and teardown.
Cached cases reuse a store whose regex cache has been populated. Setup checks
diagnostic types as well as counts.
