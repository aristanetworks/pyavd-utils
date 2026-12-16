<!--
  ~ Copyright (c) 2025-2026 Arista Networks, Inc.
  ~ Use of this source code is governed by the Apache License 2.0
  ~ that can be found in the LICENSE file.
  -->

```mermaid
---
title: Rust crate layout
---
graph LR
validation["crate validation"]
avdschema["crate avdschema"]
validation --->|depends on| avdschema
avd_lsp_support["crate avd-lsp-support"]
avd_lsp_support --->|lean dependency| avdschema
avd_lsp_support --->|lean dependency| validation
avd_lsp_support --->|lean dependency| yaml_parser
yaml_parser["crate yaml-parser"]
schema_data["crate schema-data"]
avdschema --->|depends on| schema_data
validation --->|depends on| schema_data
yaml_parser --->|optional dependency| schema_data
passwords["crate passwords"]
python_bindings["crate python-bindings"]
python_bindings --->|depends on| avdschema
python_bindings --->|depends on| validation
python_bindings --->|depends on| passwords
```

## Lean avdschema features

AVD schemas use a deliberately restricted regular-expression dialect.
`avdschema` supports Unicode-aware Perl classes (`\d`, `\s`, and `\w`, including
their uppercase complements), Unicode-safe wildcards and explicit character
classes, lookarounds, and variable-length lookbehinds. Broader Unicode
properties and scripts such as `\p{Greek}` are intentionally unsupported.
Patterns are matched against the complete value. The default features
additionally enable native performance accelerators, gzip loading, and YAML file
support.

The AVD language server consumes these crates through `avd-lsp-support`. That
crate exposes the exact schema, validation, and YAML parser API used by the LSP
and owns its lean feature selection:

```toml
avd-lsp-support = { version = "0.0.8", default-features = false }
```

Native LSP consumers can enable its `gzip` feature when needed. The browser
WASM build should retain the empty default feature set.

The optional `schema-data` feature on `yaml-parser` implements the shared
`schema-data` views for YAML values. Validation and the LSP enable this feature;
standalone parsing does not need it. It does not enable `avdschema` features.
Consumers select gzip, YAML file support, and performance accelerators directly
on their `avdschema` dependency. Unicode-aware Perl classes and variable-length
lookbehinds are always enabled.

## Validation rule groups

The combined walker uses shared conformance and consistency checks.
`validation::validate_conformance` also runs conformance alone on a parsed value and
a supplied schema view. Use the AVD Design root's `selector_dict()` view and enable
`omit_unknown_keys_on_root_dict` to project only selectors.

| Group | Rules |
| --- | --- |
| Conformance | Types/structure, key admission, duplicate mapping keys, scalar coercion/normalization, static valid values, integer bounds, string lengths/patterns, explicit null policy, deprecation/removal lifecycle, primary-key presence/non-nullness and uniqueness. |
| Consistency | Ordinary required fields and required nulls, list bounds, primary-key and additional `unique_keys` uniqueness, deprecated/replacement coexistence. |

The walker owns schema/key resolution, paths, recursion and optional output.
It calls these groups at the original execution points in a single traversal:
list bounds and uniqueness precede item validation, lifecycle and coexistence
checks precede a key's value, and missing required keys follow dictionary children.
Diagnostics-only validation does not build coerced data or retain a node list.
Primary-key uniqueness uses one implementation in both groups and honors
`allow_duplicate_primary_key`. The combined path intentionally retains raw-value
comparison behavior pending the normalization and comparison fixes in #423/#422.

Conformance permits ordinary missing required fields and required nulls, while
`restrict_null_values` independently rejects supplied nulls. Primary-key integrity
is checked even under relaxed validation. `relaxed_validation` suppresses ordinary
requiredness and coexistence; it does not select a stage. Existing root exemptions,
warning gates, removed-key traversal stopping, and absent/null/empty distinctions
remain in effect. Validation does not materialize defaults.

In Rust, combined validation may populate `ValidationOutput::coerced` even when
`result.errors` is nonempty. The conformance entrypoint returns coerced data only
when there are no errors. Both paths read primary keys directly and compare
scalar keys by their coerced values, even for diagnostics-only validation.
For example, `"010"` and `10` report a duplicate for an integer primary key.
A future standalone consistency operation must receive conforming
input under compatible schema, selector context and policy, read it without
repeating scalar checks, and run the full enabled rule set before claiming success.
Expression results and other transformations must establish or preserve conformance
before consumers rely on typed values. Selector extraction, checked loading,
inventory merging and profile orchestration remain separate work.

## Benchmarks

Run the Criterion-compatible benchmark suites locally from the repository root:

```bash
cargo bench --locked --workspace --all-features
```

Schema-store and configuration-validation suites use the small, checked-in
schema fixture at `tests/schemas/schemas.json`.
These microbenchmarks do not characterize full AVD schema startup.
Schema benchmarks measure compilation and compiled archive mapping separately;
validation and Python benchmarks compare already-valid string descriptions with
numeric descriptions requiring coercion, checking the expected output before
measurement. The Rust validation setup also checks coercion diagnostic counts.

YAML benchmarks compare owned AST parsing with `ParsedYaml`, which retains the
input and borrows its strings where possible. They cover plain text, escaped
strings, block scalars, and generated configurations at several sizes. The
`ParsedYaml` benchmarks prepare the input `String` outside measurement, matching
callers that transfer an existing buffer. Both parser cases include AST teardown.
Setup checks that both parsers return equivalent documents without errors and
retain every generated interface.

Regex validation benchmarks cover simple patterns and lookaheads, with both
matching and nonmatching values. Cold cases use a fresh store per iteration,
excluding schema compilation and store teardown from measurement; cached cases
reuse a store after preflight validation has populated its regex cache. Both
cases exclude result teardown. Setup checks the diagnostic type as well as the
count, so an internal regex error cannot stand in for an expected mismatch.

Install `cargo-codspeed` with the version pinned by `CARGO_CODSPEED_VERSION` in
`.github/workflows/codspeed.yml`. Renovate updates this pin and the workspace's
`codspeed-criterion-compat` dependency together. The CLI is a build tool, not a
workspace dependency or feature.

Build and smoke-test each CodSpeed measurement mode separately:

```bash
cargo codspeed build --locked --workspace --all-features --measurement-mode simulation
cargo codspeed run --workspace --measurement-mode simulation
cargo codspeed build --locked --workspace --all-features --measurement-mode memory
cargo codspeed run --workspace --measurement-mode memory
```

Outside a CodSpeed runner, these run commands only smoke-test the harness;
the Linux CI action collects and uploads measurements.

Simulation measures CPU work; memory analysis reports allocation metrics rather
than process RSS. Python-boundary results include the Rust allocations observed
by CodSpeed, and do not represent the full Python interpreter memory footprint.
The GitHub workflow builds and uploads each mode in an independent job after the
Rust test matrix succeeds, so one mode can finish even if the other fails.
