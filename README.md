<!--
  ~ Copyright (c) 2025-2026 Arista Networks, Inc.
  ~ Use of this source code is governed by the Apache License 2.0
  ~ that can be found in the LICENSE file.
  -->

# `pyavd-utils` 🦀

[![CI Status](https://img.shields.io/github/actions/workflow/status/aristanetworks/pyavd-utils/pull-request-management.yml?branch=main)](https://github.com/aristanetworks/pyavd-utils/actions?query=workflow%3Aci)
[![SonarCloud Coverage](https://sonarcloud.io/api/project_badges/measure?project=aristanetworks_pyavd-utils&metric=coverage)](https://sonarcloud.io/dashboard?id=aristanetworks_pyavd-utils)
[![PyPI Downloads](https://img.shields.io/pypi/dm/pyavd-utils?label=PyPI%20Downloads)](https://pypi.org/project/pyavd-utils/)
[![Supported Python Versions](https://img.shields.io/pypi/pyversions/pyavd-utils)](https://pypi.org/project/pyavd-utils/)
[![License](https://img.shields.io/github/license/aristanetworks/pyavd-utils)](https://github.com/aristanetworks/pyavd-utils/blob/main/LICENSE)

---

## ⚠️ Danger

This package is an **internal dependency** designed solely for the use of the `pyavd` Python library. It exposes low-level functionality and is not intended for direct use by end-users.

> [!CAUTION]
> **Should not be used directly** and **may not follow semantic versioning**.
>
> Changes in minor and patch versions may include breaking API changes without prior notice.
---

## Purpose

`pyavd-utils` provides functionalities in **Rust** for the Python package, **PyAVD**.

**PyAVD** is designed to expose the core logic of the **AVD** Ansible collection (`arista.avd`) as a standalone, dependency-lite Python library. This allows developers to utilize AVD's complex data processing capabilities—like **input validation**, **AVD facts generation**, and **structured configuration generation**—within custom Python applications without requiring a full Ansible installation or runtime.

This repository, `pyavd-utils`, provides functionalities to PyAVD, specifically handling the heavy lifting of data structure validation and manipulation with the speed and safety guarantees of **Rust**.

Schema compilation and source-code generation are distributed separately as `pyavd-utils-gen`.
The generation package pins the matching `pyavd-utils` release and is only needed by AVD's
development and build tooling; pyAVD runtime installations do not need it.

---

Password helpers are distributed separately as `pyavd-passwords`, which has no Python
package dependencies. Third-party packages needing only these helpers can depend on
`pyavd-passwords` and import from `pyavd_passwords`. Existing imports from
`pyavd_utils.passwords` continue to work through Python re-exports.

All three packages require Python 3.11 or later.

## Contribution and Development

We welcome contributions to the `pyavd-utils` project. As this is a performance-focused component, any contributions should include thorough testing and benchmarking to ensure stability and verify performance improvements.

Please refer to the main [AVD GitHub repository](https://github.com/aristanetworks/avd) for general contribution guidelines.

### AVD Design schema root

Dynamic keys belong to the AVD Design root. Its compiled model and view keep dynamic
key declarations separate from ordinary dictionary schemas. Static keys use direct lookup;
dynamic names are resolved from input values or schema defaults when needed.

Stores accept four schemas: `avd_design`, `eos_config`, `eos_designs_facts_protocol`, and
`cv_deploy`. Schema names and references normalize `eos_designs` and `eos_cli_config_gen`
to `avd_design` and `eos_config` during loading. Source files may use either spelling; a source
store contains only one name from each pair. Serialized references use canonical names.
Rust and runtime Python APIs use `SchemaName` for schema identities. Python callers import
it from `pyavd_utils.schema_store`, for example `SchemaName.EosConfig`. Generation APIs
keep string arguments, which are converted alongside source-loading boundaries.
Store documents silently skip a top-level `avd_meta_schema` entry.

### Custom structured configuration

At the AVD Design root, configured prefixes select EOS Config keys:

```yaml
custom_structured_configuration_prefix: [custom_, 123]
custom_router_bgp:
  as: 65000
123hostname: leaf1
```

Input prefixes override schema defaults; an empty list disables matching. Static and exact
dynamic keys take precedence. Matching values use relaxed validation: types, constraints,
primary keys, uniqueness, and deprecations are checked. Required fields and conflicts between
deprecated and replacement keys are checked by full validation of the final merged configuration.
Diagnostics and coerced output retain the original keys. `resolved_root_keys` includes matched keys with declared EOS Config schemas
for subsequent schema lookup.

Full-store compilation binds the EOS Config schema to the AVD Design root. Compiling an
individual schema for documentation or Python generation does not require that dependency.

### Python model generation

Python model generation selects a `class_name`. Supported
classes are `EosDesigns`, `EosCliConfigGen`, `EosDesignsFactsProtocol`, and `CvDeploy`.
`AVDDesign` and `EOSConfig` select the same schemas as `EosDesigns` and `EosCliConfigGen`.
The requested class name is used in the output; schema names are selected internally.

### Root dictionary output

Validation preserves unknown input keys by default. Set
`Configuration(omit_unknown_keys_on_root_dict=True)` to omit unmatched root keys
from the data returned by `get_validated_data`. Static keys, resolved dynamic keys,
and custom-prefix keys are retained. Nested dictionaries and validation diagnostics
are unchanged; omitting a key does not suppress an unexpected-key violation.

### Merge queue

Once the merge queue is enabled for `main`, maintainers can enqueue a pull request after its required reviews and checks pass.
The queue runs `required-checks` and `Autofix - run pre-commit` on a temporary commit containing the latest `main` and preceding queued changes.
Successful pull request checks do not replace this validation, and contributors do not need to update their branch just because `main` advances.

If a pull request leaves the queue because validation fails, inspect the failed run, fix the cause, and enqueue it again after its checks pass.
Pre-commit failures block the queue run; autofix commits are only submitted outside merge-group runs.
Avoid routinely jumping to the front of the queue, because reordering rebuilds the entries behind it.

## License

`pyavd-utils` is licensed under Apache2. See the [LICENSE](https://github.com/aristanetworks/pyavd-utils/blob/main/LICENSE) file for details.
