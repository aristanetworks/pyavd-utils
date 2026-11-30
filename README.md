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

### Prefix-based schema keys

Named schema roots can declare `prefix_keys` so validation and schema navigation recognize
keys such as `custom_structured_configuration_router_bgp`:

```yaml
type: dict
keys:
  custom_structured_configuration_prefix:
    type: list
    items:
      type: str
    default: ["custom_structured_configuration_"]
prefix_keys:
  - prefixes_key: custom_structured_configuration_prefix
    include_suffix_in_data: true
    relaxed_validation: true
    schema_ref: "eos_config#"
```

With `include_suffix_in_data: true`, the suffix selects a static key in the referenced
dictionary, so the example validates the value against `eos_config#/keys/router_bgp`.
With `false`, the complete value is validated against `schema_ref` directly.
An empty suffix is treated as an undeclared target key when suffix selection is enabled.

Use `prefixes: ["custom_"]` for static prefixes. Static prefixes take precedence over
`prefixes_key`; otherwise an explicitly supplied input value overrides the sibling field's
schema default, including an empty list. At least one prefix source is required.
Dynamic and prefix declarations are normalized into a shared key lookup before validation.
Input names and prefixes use the same scalar-to-string coercion as string validation.
Static keys take precedence over dynamic keys, which take precedence over prefix keys.
All matching prefixes are considered until a declared target key is found, in declaration
order. An undeclared suffix follows the target dictionary's `allow_other_keys` setting.

`relaxed_validation` defaults to false. Enable it for configuration patches merged into
existing data: it suppresses required-field and deprecated/replacement conflict checks for the
matched value and its descendants, while type checks, list primary-key validation, and
deprecation warnings still apply. Full validation of the final merged configuration enforces
the deferred checks. Coerced output retains the original prefixed key, and diagnostics point
to that key in the input. With suffix selection, replacement-key diagnostics and strict
conflict checks use the same prefix as the deprecated key.

AVD must add the declaration to its schema sources and regenerate its metaschema and compiled
archives to enable this behavior. Compiled archives from before this feature must be rebuilt.

### Merge queue

Once the merge queue is enabled for `main`, maintainers can enqueue a pull request after its required reviews and checks pass.
The queue runs `required-checks` and `Autofix - run pre-commit` on a temporary commit containing the latest `main` and preceding queued changes.
Successful pull request checks do not replace this validation, and contributors do not need to update their branch just because `main` advances.

If a pull request leaves the queue because validation fails, inspect the failed run, fix the cause, and enqueue it again after its checks pass.
Pre-commit failures block the queue run; autofix commits are only submitted outside merge-group runs.
Avoid routinely jumping to the front of the queue, because reordering rebuilds the entries behind it.

## License

`pyavd-utils` is licensed under Apache2. See the [LICENSE](https://github.com/aristanetworks/pyavd-utils/blob/main/LICENSE) file for details.
