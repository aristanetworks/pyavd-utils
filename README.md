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

Both `pyavd-utils` and `pyavd-utils-gen` require Python 3.11 or later.

## Contribution and Development

We welcome contributions to the `pyavd-utils` project. As this is a performance-focused component, any contributions should include thorough testing and benchmarking to ensure stability and verify performance improvements.

Please refer to the main [AVD GitHub repository](https://github.com/aristanetworks/avd) for general contribution guidelines.

### AVD Design schema root

Dynamic keys belong to the AVD Design root. Its compiled model and view keep dynamic
key declarations separate from ordinary dictionary schemas. Static keys use direct lookup;
dynamic names are resolved from input values or schema defaults when needed.

Compilation normalizes `eos_designs` and `eos_cli_config_gen` to `avd_design` and `eos_config`.
Callers may use either spelling; a source store contains only one name from each pair.
Source references and generated Python class names retain their existing spelling.
The dedicated root model uses archive format version 2.

### Custom structured configuration

Validation and schema navigation recognize custom structured configuration on the `avd_design`
root. Prefixes come from `custom_structured_configuration_prefix`, falling back to that field's
schema default only when the input field is absent. An explicit empty list disables matching.
Numeric prefix values are accepted using the same scalar-to-string coercion as string validation.

For example, `custom_structured_configuration_router_bgp` uses the schema for
`eos_config#/keys/router_bgp` with the default prefix. A numeric prefix `123` similarly lets
`123router_bgp` use that schema. Full-store compilation requires `eos_config` whenever the store
contains `avd_design` and records its dictionary reference in archive format version 2.
Runtime loading verifies the reference; selected-schema generation does not require it.
The AVD Design root holds the EOS Config reference. Custom keys normalize into the same
lookup as dynamic keys before validation.
Static keys take precedence over exact dynamic names, which take precedence over custom prefix matches. Overlapping
prefixes are considered in input order until a declared EOS Config key is found. An undeclared
suffix follows the EOS Config dictionary's `allow_other_keys` setting.

Custom structured configuration always uses relaxed validation: required-field and
deprecated/replacement conflict checks are deferred until full validation of the final merged
configuration. Types, constraints, list primary-key validation, and deprecation warnings still
apply. Coerced output and diagnostics retain the original prefixed input key.

### Merge queue

Once the merge queue is enabled for `main`, maintainers can enqueue a pull request after its required reviews and checks pass.
The queue runs `required-checks` and `Autofix - run pre-commit` on a temporary commit containing the latest `main` and preceding queued changes.
Successful pull request checks do not replace this validation, and contributors do not need to update their branch just because `main` advances.

If a pull request leaves the queue because validation fails, inspect the failed run, fix the cause, and enqueue it again after its checks pass.
Pre-commit failures block the queue run; autofix commits are only submitted outside merge-group runs.
Avoid routinely jumping to the front of the queue, because reordering rebuilds the entries behind it.

## License

`pyavd-utils` is licensed under Apache2. See the [LICENSE](https://github.com/aristanetworks/pyavd-utils/blob/main/LICENSE) file for details.
