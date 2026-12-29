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
    AvdDesignOutput<'input, <YamlFragment as InventoryFragment>::Value<'input>>;

// The merged values borrow the parsed fragments. Keep both together for the lifetime
// of the Python handle so creating it does not copy or encode the merged data.
self_cell!(
    struct ResolvedInventoryCell {
        owner: YamlInventory,

        #[not_covariant]
        dependent: ResolvedInventory,
    }

    impl {Debug}
);

/// AVD Design inventories assembled from YAML fragments.
#[pyo3::pymodule]
pub(crate) mod _inventory {
    use std::num::NonZeroUsize;

    use avd_inventory::AddFragmentError;
    use avd_inventory::InventoryFragment as _;
    use avd_inventory::ValidationIssue as InventoryIssue;
    use avd_inventory::ValidationOptions;
    use avdschema::SchemaName;
    use pyo3::Bound;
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

    use super::ResolvedInventoryCell;
    use super::YamlFragment;
    use super::YamlInventory;
    #[pymodule_export]
    use crate::python_inventory::get_validated_python_inventory;
    use crate::schema_store::get_store;
    use crate::validation::_validation::Configuration;
    use crate::validation::_validation::SourceSpan;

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

    /// One input issue and the devices it affects.
    #[pyclass(frozen, module = "pyavd_utils.inventory")]
    pub(crate) struct ValidationIssue(InventoryIssue);

    #[pymethods]
    impl ValidationIssue {
        #[getter]
        fn severity(&self) -> &'static str {
            self.0.severity.as_str()
        }

        #[getter]
        fn kind(&self) -> &'static str {
            self.0.kind.as_str()
        }

        #[getter]
        fn devices(&self) -> Vec<String> {
            self.0.devices.to_vec()
        }

        #[getter]
        fn path(&self) -> Vec<String> {
            self.0.path.clone()
        }

        #[getter]
        fn message(&self) -> &str {
            &self.0.message
        }

        #[getter]
        fn source(&self) -> Option<&str> {
            self.0.source.as_deref()
        }

        #[getter]
        fn span(&self) -> Option<SourceSpan> {
            self.0.span.clone().map(SourceSpan::from)
        }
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
            let ok = resolved.with_dependent(|_, output| !output.has_errors());
            self.state = InventoryState::Resolved(resolved);
            Ok(ok)
        }

        /// Encode one device's validated inputs as JSON. Returns None for unknown devices
        /// or when any validation error blocked the inventory.
        fn inputs_for_device(&self, py: Python<'_>, device: &str) -> PyResult<Option<String>> {
            let resolved = resolved_inventory(&self.state)?;
            py.detach(|| {
                resolved.with_dependent(|_, output| {
                    output
                        .inputs_for_device(device)
                        .map(YamlFragment::encode_json)
                        .transpose()
                })
            })
            .map_err(|error| {
                PyRuntimeError::new_err(format!("Could not encode device inputs: {error}"))
            })
        }

        /// Return the inventory's validation errors and warnings after resolving.
        fn validation_issues(&self) -> PyResult<Vec<ValidationIssue>> {
            Ok(
                resolved_inventory(&self.state)?.with_dependent(|_, output| {
                    output
                        .validation_issues()
                        .into_iter()
                        .map(ValidationIssue)
                        .collect()
                }),
            )
        }
    }

    fn resolved_inventory(state: &InventoryState) -> PyResult<&ResolvedInventoryCell> {
        match state {
            InventoryState::Resolved(resolved) => Ok(resolved),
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
        let issues: Vec<_> = failure
            .validation_issues()
            .into_iter()
            .map(ValidationIssue)
            .collect();
        match exception.value(py).setattr("issues", issues) {
            Ok(()) => exception,
            Err(error) => error,
        }
    }
}
