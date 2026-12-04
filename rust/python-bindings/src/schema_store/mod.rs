// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::path::PathBuf;
use std::sync::OnceLock;

use avdschema::Store;
use log::info;
use pyo3::PyResult;
use pyo3::exceptions::PyRuntimeError;
use pyo3::pyfunction;

pub(crate) static STORE: OnceLock<Store> = OnceLock::new();

pub(crate) fn get_store() -> PyResult<&'static Store> {
    STORE.get().ok_or_else(|| {
        PyRuntimeError::new_err(
            "The schema store was not initialized. \
             Initialization can only happen once, and must be done before running any validations."
                .to_owned(),
        )
    })
}

fn already_initialized_error() -> pyo3::PyErr {
    PyRuntimeError::new_err(
        "Unable to initialize the schema store. \
         Initialization can only happen once, and must be done before running any validations."
            .to_owned(),
    )
}

/// Shared schema store helpers.
#[pyo3::pymodule]
pub(crate) mod _schema_store {
    #[pymodule_export]
    use avdschema::SchemaName;
    use pyo3::pyclass;
    use pyo3::pymethods;

    use super::PathBuf;
    use super::PyResult;
    use super::PyRuntimeError;
    use super::STORE;
    use super::Store;
    use super::already_initialized_error;
    use super::get_store;
    use super::info;
    use super::pyfunction;

    /// Minimal metadata for a resolved schema node.
    #[pyclass(frozen, get_all)]
    pub(crate) struct SchemaInfo {
        pub schema_type: &'static str,
        pub primary_key: Option<String>,
    }

    /// A root schema selection supplied by a dynamic-key declaration.
    #[pyclass(from_py_object, frozen, eq, module = "pyavd_utils.schema_store")]
    #[derive(Clone, Debug, PartialEq, Eq)]
    pub(crate) struct DynamicRootKeySource {
        source: avdschema::DynamicKeySource,
    }

    #[pymethods]
    impl DynamicRootKeySource {
        #[new]
        fn new(dynamic_key_source: &str) -> PyResult<Self> {
            avdschema::DynamicKeySource::try_from(dynamic_key_source)
                .map(|source| Self { source })
                .map_err(|error| pyo3::exceptions::PyValueError::new_err(error.to_string()))
        }

        #[classattr]
        fn kind() -> &'static str {
            "dynamic"
        }

        #[getter]
        fn dynamic_key_source(&self) -> &'static str {
            self.source.path()
        }

        fn __repr__(&self) -> String {
            format!(
                "DynamicRootKeySource(dynamic_key_source={:?})",
                self.source.path()
            )
        }
    }

    /// Portable root schema selection metadata; store-local schema identifiers stay in Rust.
    #[pyclass(from_py_object, frozen, eq, module = "pyavd_utils.schema_store")]
    #[derive(Clone, Debug, PartialEq, Eq)]
    pub(crate) struct ResolvedRootKey {
        source: avdschema::RootKeySource,
    }

    impl From<avdschema::ResolvedRootKey> for ResolvedRootKey {
        fn from(value: avdschema::ResolvedRootKey) -> Self {
            Self {
                source: value.source,
            }
        }
    }

    #[pymethods]
    impl ResolvedRootKey {
        #[new]
        fn new(source: DynamicRootKeySource) -> Self {
            Self {
                source: avdschema::RootKeySource::Dynamic(source.source),
            }
        }

        #[getter]
        fn source(&self) -> DynamicRootKeySource {
            let avdschema::RootKeySource::Dynamic(source) = self.source;
            DynamicRootKeySource { source }
        }

        fn __repr__(&self) -> String {
            format!("ResolvedRootKey(source={})", self.source().__repr__())
        }
    }

    #[pyfunction]
    /// Validate and memory-map the process-wide compiled schema store.
    ///
    /// Initialization can happen only once per process and must happen before validation.
    pub(crate) fn init_store_from_file(file: PathBuf) -> PyResult<()> {
        info!("Initialize the schema store from file.");
        if STORE.get().is_some() {
            return Err(already_initialized_error());
        }

        let store = Store::from_file(&file).map_err(|err| {
            PyRuntimeError::new_err(format!(
                "Error while loading the Schema Store from file: {err}"
            ))
        })?;

        STORE
            .set(store)
            .map_err(|_store| already_initialized_error())
            .inspect(|()| info!("Initialized the schema store from file."))
    }

    #[pyfunction]
    /// Return minimal schema metadata at the given data path.
    ///
    /// A validation result's records resolve root keys without the input document.
    /// Without a map, lookup retains the empty-input schema-default resolution rules.
    #[pyo3(signature = (schema_name, data_path, resolved_root_keys=None))]
    pub(crate) fn get_schema_info(
        schema_name: SchemaName,
        data_path: Vec<String>,
        resolved_root_keys: Option<std::collections::BTreeMap<String, ResolvedRootKey>>,
    ) -> PyResult<Option<SchemaInfo>> {
        if !matches!(schema_name, SchemaName::EosConfig | SchemaName::AvdDesign) {
            return Err(PyRuntimeError::new_err(format!(
                "Schema name '{schema_name}' is not supported by get_schema_info. Supported schemas are SchemaName.EosConfig and SchemaName.AvdDesign."
            )));
        }
        let store = get_store()?;
        let resolved_root_keys = resolved_root_keys.map(|map| {
            let mut resolved = avdschema::ResolvedRootKeys::default();
            for (key, selection) in map {
                let avdschema::RootKeySource::Dynamic(source) = selection.source;
                if let Some(avdschema::SchemaView::Dict(root)) = store.get(schema_name)
                    && let Some(schema) = root.dynamic_key(source.path())
                {
                    resolved.insert(
                        key,
                        avdschema::ResolvedRootKey {
                            source: selection.source,
                            schema_id: schema.id(),
                        },
                    );
                }
            }
            resolved
        });
        store
            .get_schema_info(schema_name, &data_path, resolved_root_keys.as_ref())
            .map(|info| {
                info.map(|info| SchemaInfo {
                    schema_type: info.schema_type,
                    primary_key: info.primary_key.map(ToOwned::to_owned),
                })
            })
            .map_err(|err| {
                PyRuntimeError::new_err(format!("Error while resolving schema path: {err}"))
            })
    }
}
