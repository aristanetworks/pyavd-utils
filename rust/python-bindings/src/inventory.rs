// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Python handle for the YAML AVD Design inventory.

#![allow(
    clippy::mem_forget,
    reason = "self_cell internally uses mem::forget to construct its self-referential owner"
)]

use avd_inventory::AvdDesignOutput;
use avd_inventory::Inventory;
use avd_inventory::InventoryFragment;
use avd_inventory::YamlFragment;
use self_cell::self_cell;

type YamlInventory = Inventory<YamlFragment>;
type ResolvedInventory<'input> =
    AvdDesignOutput<'input, <YamlFragment as InventoryFragment>::Value>;

// The merged values borrow the parsed fragments. Keep both together for the lifetime
// of the Python handle so creating it does not copy or encode the merged data.
self_cell!(
    struct ResolvedInventoryCell {
        owner: YamlInventory,

        #[covariant]
        dependent: ResolvedInventory,
    }

    impl {Debug}
);

/// AVD Design inventories assembled from YAML fragments.
#[pyo3::pymodule]
pub(crate) mod _inventory {
    use std::num::NonZeroUsize;

    use avd_inventory::AddFragmentError;
    use avd_inventory::FragmentErrorKind;
    use avd_inventory::FragmentPass;
    use avd_inventory::InventoryFragment as _;
    use avd_inventory::ValidationOptions;
    use avdschema::SchemaName;
    use pyo3::Bound;
    use pyo3::Py;
    use pyo3::PyErr;
    use pyo3::PyResult;
    use pyo3::Python;
    use pyo3::create_exception;
    use pyo3::exceptions::PyRuntimeError;
    use pyo3::exceptions::PyValueError;
    use pyo3::pyclass;
    use pyo3::pymethods;
    use pyo3::types::PyAnyMethods as _;
    use pyo3::types::PyModule;
    use pyo3::types::PyModuleMethods as _;
    use schema_merge::ListMerge;
    use schema_merge::MergeMode;
    use schema_merge::MergeOptions;

    use super::ResolvedInventory;
    use super::ResolvedInventoryCell;
    use super::YamlFragment;
    use super::YamlInventory;
    use crate::schema_store::get_store;
    use crate::validation::_validation::Configuration;
    use crate::validation::_validation::SourceSpan;
    use crate::validation::_validation::ValidationResult;
    use crate::validation::_validation::Violation;

    create_exception!(
        pyavd_utils.inventory,
        FragmentError,
        PyValueError,
        "A YAML fragment could not be added."
    );

    #[pymodule_init]
    fn init(module: &Bound<'_, PyModule>) -> PyResult<()> {
        module.add("FragmentError", module.py().get_type::<FragmentError>())
    }

    #[derive(Debug)]
    enum InventoryState {
        Collecting(YamlInventory),
        Resolved(ResolvedInventoryCell),
    }

    /// Findings from conforming one fragment for the affected devices.
    #[pyclass(frozen, get_all, module = "pyavd_utils.inventory")]
    pub(crate) struct FragmentDiagnostic {
        pub source: String,
        pub devices: Vec<String>,
        pub stage: &'static str,
        pub result: Py<ValidationResult>,
    }

    /// Collect, merge, and validate YAML fragments in AVD Design inventory order.
    #[pyclass(module = "pyavd_utils.inventory")]
    #[derive(Debug)]
    pub(crate) struct AvdDesignInventory {
        state: InventoryState,
    }

    #[pymethods]
    impl AvdDesignInventory {
        #[new]
        fn new() -> Self {
            Self {
                state: InventoryState::Collecting(YamlInventory::new()),
            }
        }

        /// Parse one YAML mapping and apply it to the given devices after their earlier fragments.
        #[pyo3(signature = (yaml, *, devices, source="", merge_behavior="replace"))]
        fn add_fragment(
            &mut self,
            py: Python<'_>,
            yaml: String,
            devices: Vec<String>,
            source: &str,
            merge_behavior: &str,
        ) -> PyResult<()> {
            let InventoryState::Collecting(inventory) = &mut self.state else {
                return Err(already_resolved());
            };
            let fragment = YamlFragment {
                yaml,
                devices,
                source: source.into(),
                merge: merge_options(merge_behavior)?,
            };
            py.detach(|| inventory.add_fragment(fragment))
                .map(|_| ())
                .map_err(|error| fragment_error(py, error))
        }

        /// Seal the inventory and run conformance, merging, and consistency validation.
        ///
        /// Returns false if any input failed validation. Diagnostics remain available.
        #[pyo3(signature = (*, configuration=None, validation_threads=None))]
        fn resolve(
            &mut self,
            py: Python<'_>,
            configuration: Option<Configuration>,
            validation_threads: Option<NonZeroUsize>,
        ) -> PyResult<bool> {
            let InventoryState::Collecting(inventory) = &mut self.state else {
                return Err(already_resolved());
            };
            let store = get_store()?;
            let mut options = ValidationOptions::new(SchemaName::AvdDesign);
            options.validation = configuration.map(Into::into).unwrap_or_default();
            options.validation_threads = validation_threads;
            let resolved = py.detach(|| {
                let collected = std::mem::take(inventory);
                match ResolvedInventoryCell::try_new_or_recover(collected, |owner| {
                    owner.resolve_avd_design(store, &options)
                }) {
                    Ok(resolved) => Ok(resolved),
                    Err((collected, error)) => {
                        *inventory = collected;
                        Err(PyRuntimeError::new_err(error.to_string()))
                    }
                }
            })?;
            let ok = !resolved.borrow_dependent().has_errors();
            self.state = InventoryState::Resolved(resolved);
            Ok(ok)
        }

        /// Encode one device's validated inputs as JSON. Returns None for unknown devices
        /// or when any validation error blocked the inventory.
        fn inputs_for_device(&self, py: Python<'_>, device: &str) -> PyResult<Option<String>> {
            let resolved = resolved_inventory(&self.state)?;
            py.detach(|| {
                resolved
                    .inputs_for_device(device)
                    .map(YamlFragment::encode_json)
                    .transpose()
            })
            .map_err(|error| {
                PyRuntimeError::new_err(format!("Could not encode device inputs: {error}"))
            })
        }

        /// Return fragment conformance findings grouped by fragment and affected devices.
        fn fragment_diagnostics(&self, py: Python<'_>) -> PyResult<Vec<FragmentDiagnostic>> {
            resolved_inventory(&self.state)?
                .fragment_diagnostics()
                .iter()
                .map(|diagnostic| {
                    let result = ValidationResult::from_findings(
                        diagnostic.result.errors.clone(),
                        diagnostic.result.warnings.clone(),
                        None,
                    )?;
                    Ok(FragmentDiagnostic {
                        source: diagnostic.source.to_string(),
                        devices: diagnostic.devices.clone(),
                        stage: match diagnostic.pass {
                            FragmentPass::Selectors => "selectors",
                            FragmentPass::Full => "full",
                        },
                        result: Py::new(py, result)?,
                    })
                })
                .collect()
        }

        /// Return post-merge findings for a device if the inventory reached consistency validation.
        fn consistency_for_device(&self, device: &str) -> PyResult<Option<ValidationResult>> {
            resolved_inventory(&self.state)?
                .consistency_for_device(device)
                .map(|result| {
                    ValidationResult::from_findings(
                        result.errors.clone(),
                        result.warnings.clone(),
                        None,
                    )
                })
                .transpose()
        }
    }

    fn resolved_inventory(state: &InventoryState) -> PyResult<&ResolvedInventory<'_>> {
        match state {
            InventoryState::Resolved(resolved) => Ok(resolved.borrow_dependent()),
            InventoryState::Collecting(_) => {
                Err(PyRuntimeError::new_err("Resolve the inventory first."))
            }
        }
    }

    fn already_resolved() -> PyErr {
        PyRuntimeError::new_err("The inventory has already been resolved.")
    }

    fn merge_options(behavior: &str) -> PyResult<MergeOptions> {
        let (mode, list_merge) = match behavior {
            "replace" => (MergeMode::Shallow, ListMerge::Replace),
            "deep_merge_list_replace" => (MergeMode::Deep, ListMerge::Replace),
            "deep_merge_list_append" => (MergeMode::Deep, ListMerge::AppendUnique),
            _ => {
                return Err(PyValueError::new_err(format!(
                    "Unknown merge behavior: {behavior}"
                )));
            }
        };
        Ok(MergeOptions {
            mode,
            list_merge,
            ..MergeOptions::default()
        })
    }

    fn fragment_error(py: Python<'_>, failure: AddFragmentError) -> PyErr {
        let exception = FragmentError::new_err(failure.to_string());
        let source = failure.source.to_string();
        let violations: Vec<_> = match failure.kind {
            FragmentErrorKind::Yaml(errors) => errors
                .into_iter()
                .map(|error| {
                    let span = error.span.to_range();
                    Violation {
                        message: error.kind.to_string(),
                        path: Vec::new(),
                        source: Some(source.clone()),
                        span: Some(SourceSpan {
                            start: span.start,
                            end: span.end,
                        }),
                    }
                })
                .collect(),
            _ => Vec::new(),
        };
        let value = exception.value(py);
        match value
            .setattr("source", source)
            .and_then(|()| value.setattr("violations", violations))
        {
            Ok(()) => exception,
            Err(error) => error,
        }
    }
}
