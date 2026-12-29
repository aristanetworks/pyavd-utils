// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! A worker-local inventory retaining raw Python fragments until schema-directed loads.
use std::num::NonZeroUsize;
use std::sync::Arc;
use std::sync::OnceLock;

use avd_inventory::AddFragmentError;
use avd_inventory::FragmentSchema;
use avd_inventory::Inventory;
use avd_inventory::InventoryFragment;
use avd_inventory::ParsedFragment;
use avd_inventory::PyValueFragment;
use avd_inventory::ValidationError;
use avd_inventory::ValidationOptions;
use avdschema::SchemaName;
use avdschema::SchemaView;
use pyo3::exceptions::PyRuntimeError;
use pyo3::exceptions::PyTypeError;
use pyo3::prelude::*;
use pyvalue::PyValue;
use schema_merge::MergeOptions;
use schema_merge::MergedValue;

use crate::python_input::MaterializedInput;
use crate::python_input::PythonInputError;
use crate::python_input::RootLoad;
use crate::python_input::materialize_mapping;
use crate::schema_store::get_store;
use crate::validation::_validation::Configuration;
use crate::validation::_validation::ValidatedPythonDataResult;
use crate::validation::_validation::ValidationResult;

#[derive(Debug)]
struct PythonStorage {
    raw: Py<PyAny>,
    origin_getter: Option<Py<PyAny>>,
    extra_keys: Vec<String>,
    warn_eos_config_keys: bool,
    selectors: OnceLock<MaterializedInput>,
    full: OnceLock<MaterializedInput>,
    metadata: OnceLock<PyValue>,
}
#[derive(Debug)]
struct PythonFragment(Arc<PythonStorage>);

#[derive(Debug)]
struct ConversionFailed;
impl std::fmt::Display for ConversionFailed {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Python input conversion failed")
    }
}
impl std::error::Error for ConversionFailed {}

impl InventoryFragment for PythonFragment {
    type Storage = Arc<PythonStorage>;
    type Value<'input> = PyValue;
    fn root(_storage: &Self::Storage) -> Option<&PyValue> {
        None
    }
    fn decode(self) -> Result<ParsedFragment<Self::Storage>, AddFragmentError> {
        Ok(ParsedFragment {
            value: self.0,
            source: Arc::from(""),
            devices: vec!["host".into()],
            merge: MergeOptions::default(),
        })
    }
    fn load<'input>(
        storage: &'input Self::Storage,
        schema: FragmentSchema<'_, '_, '_>,
    ) -> Result<&'input PyValue, ValidationError> {
        let selectors = matches!(schema, FragmentSchema::Selectors(_));
        let slot = if selectors {
            &storage.selectors
        } else {
            &storage.full
        };
        if slot.get().is_none() {
            let mut snapshot = Python::attach(|py| {
                let eos = get_store()?.get(SchemaName::EosConfig);
                materialize_mapping(
                    storage.raw.bind(py),
                    storage
                        .origin_getter
                        .as_ref()
                        .map(|getter| getter.bind(py).clone()),
                    |key| {
                        if schema.includes(key)
                            || (!selectors && storage.extra_keys.iter().any(|extra| extra == key))
                        {
                            RootLoad::Value
                        } else if !selectors
                            && matches!(schema, FragmentSchema::Resolved(_))
                            && storage.warn_eos_config_keys
                            && matches!(eos,Some(SchemaView::Dict(dict)) if dict.key(key).is_some())
                        {
                            RootLoad::NameOnly
                        } else {
                            RootLoad::Skip
                        }
                    },
                    if selectors {
                        None
                    } else {
                        storage.selectors.get()
                    },
                )
            })
            .map_err(|error| ValidationError::Load(Box::new(error)))?;
            if !selectors {
                let mut metadata = Vec::new();
                if let PyValue::Dict(entries) = &mut snapshot.value {
                    let mut projected = Vec::with_capacity(entries.len());
                    for (key, value) in std::mem::take(entries) {
                        if let PyValue::String(name) = &key
                            && storage.extra_keys.contains(name)
                            && !schema.includes(name)
                        {
                            metadata.push((key, value));
                        } else {
                            projected.push((key, value));
                        }
                    }
                    *entries = projected;
                }
                let _ = storage.metadata.set(PyValue::Dict(metadata));
            }
            let _ = slot.set(snapshot);
        }
        let snapshot = slot
            .get()
            .ok_or_else(|| ValidationError::Load("Missing loaded Python fragment".into()))?;
        if !snapshot.input_errors.is_empty() {
            return Err(ValidationError::Load(Box::new(ConversionFailed)));
        }
        Ok(&snapshot.value)
    }
    fn encode_json(value: &MergedValue<'_, PyValue>) -> Result<String, serde_json::Error> {
        PyValueFragment::encode_json(value)
    }
}

/// Validate one device's raw Python mapping through an inventory. Only schema roots
/// are materialized. AVD Design selectors are loaded before the resolved full pass.
#[pyfunction]
#[pyo3(signature = (data, schema_name, configuration=None, *, origin_getter=None, extra_keys=Vec::new()))]
pub(crate) fn get_validated_python_inventory(
    py: Python<'_>,
    data: &Bound<'_, PyAny>,
    schema_name: SchemaName,
    configuration: Option<Configuration>,
    origin_getter: Option<Py<PyAny>>,
    extra_keys: Vec<String>,
) -> PyResult<ValidatedPythonDataResult> {
    if !data.is_instance(&py.import("collections.abc")?.getattr("Mapping")?)? {
        return Err(PyTypeError::new_err(
            "Python inventory fragments must be mappings",
        ));
    }
    let mut options = ValidationOptions::new(schema_name);
    options.validation = configuration.map(Into::into).unwrap_or_default();
    options.validation.omit_unknown_keys_on_root_dict = true;
    options.validation_threads = NonZeroUsize::new(1);
    let storage = Arc::new(PythonStorage {
        raw: data.clone().unbind(),
        origin_getter,
        extra_keys,
        warn_eos_config_keys: options.validation.warn_eos_config_keys,
        selectors: OnceLock::new(),
        full: OnceLock::new(),
        metadata: OnceLock::new(),
    });
    let mut inventory = Inventory::<PythonFragment>::new();
    inventory
        .add_fragment(PythonFragment(storage.clone()))
        .map_err(|error| PyRuntimeError::new_err(error.to_string()))?;
    let outcome = py.detach(|| {
        inventory
            .merge_and_validate(get_store()?, &options)
            .map_err(|error| match error {
                ValidationError::Load(error) => match error.downcast::<PyErr>() {
                    Ok(error) => *error,
                    Err(error) => PyRuntimeError::new_err(error.to_string()),
                },
                error => PyRuntimeError::new_err(error.to_string()),
            })
    });
    let snapshot = storage.full.get().or_else(|| storage.selectors.get());
    let input_errors = snapshot
        .into_iter()
        .flat_map(|snapshot| &snapshot.input_errors)
        .map(|error| PythonInputError {
            path: error.path.clone(),
            kind: error.kind.clone(),
            input_type: error.input_type.clone(),
            message: error.message.clone(),
        })
        .collect::<Vec<_>>();
    let origins = || {
        snapshot
            .into_iter()
            .flat_map(|snapshot| &snapshot.origins)
            .map(|origin| (origin.path.clone(), origin.source.clone(), origin.fallback))
            .collect::<Vec<_>>()
    };
    if !input_errors.is_empty() {
        return Ok(ValidatedPythonDataResult {
            input_errors,
            origins: origins(),
            validation_result: None,
            validated_data: None,
        });
    }
    let output = outcome?;
    let mut combined = ::validation::ValidationResult::default();
    for diagnostic in output.fragment_diagnostics {
        combined.errors.extend(diagnostic.result.errors);
        combined.warnings.extend(diagnostic.result.warnings);
        combined.infos.extend(diagnostic.result.infos);
    }
    let mut validated_data = None;
    for (_, device) in output.devices {
        let device = Arc::try_unwrap(device).map_err(|_shared| {
            PyRuntimeError::new_err("Unexpected shared device in one-device Python inventory")
        })?;
        combined.errors.extend(device.validation.errors);
        combined.warnings.extend(device.validation.warnings);
        combined.infos.extend(device.validation.infos);
        combined
            .resolved_root_keys
            .extend(device.validation.resolved_root_keys);
        validated_data = device.validated_data;
    }
    append_metadata(&mut validated_data, &storage)?;
    let locations = if combined.errors.is_empty() && combined.warnings.is_empty() {
        Vec::new()
    } else {
        origins()
    };
    Ok(ValidatedPythonDataResult {
        input_errors: Vec::new(),
        origins: locations,
        validated_data,
        validation_result: Some(Py::new(
            py,
            ValidationResult::from_validation_result(py, combined, schema_name)?,
        )?),
    })
}

fn append_metadata(validated_data: &mut Option<String>, storage: &PythonStorage) -> PyResult<()> {
    // Append caller metadata without reparsing JSON or collapsing typed keys.
    let Some(text) = validated_data else {
        return Ok(());
    };
    let Some(PyValue::Dict(metadata)) = storage.metadata.get() else {
        return Ok(());
    };
    for (key, value) in metadata {
        let encoded_key = serde_json::to_string(key)
            .map_err(|error| PyRuntimeError::new_err(error.to_string()))?;
        let encoded_value = serde_json::to_string(value)
            .map_err(|error| PyRuntimeError::new_err(error.to_string()))?;
        text.pop();
        if text.len() > 1 {
            text.push(',');
        }
        text.push_str(&encoded_key);
        text.push(':');
        text.push_str(&encoded_value);
        text.push('}');
    }
    Ok(())
}
