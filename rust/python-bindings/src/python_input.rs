// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Explicit conversion from Python objects to interpreter-independent values.

use std::collections::HashSet;

use pyo3::PyTypeInfo as _;
use pyo3::prelude::*;
use pyo3::types::PyBool;
use pyo3::types::PyDict;
use pyo3::types::PyFloat;
use pyo3::types::PyInt;
use pyo3::types::PyList;
use pyo3::types::PyString;
use pyo3::types::PyTuple;
use pyvalue::PyInteger;
use pyvalue::PyValue;

/// A data conversion problem, separate from schema validation diagnostics.
#[pyclass(frozen, get_all)]
#[derive(Clone, Debug)]
pub(crate) struct PythonInputError {
    pub path: Vec<String>,
    pub kind: String,
    pub input_type: String,
    pub message: String,
}

/// No partially converted input is available when any conversion problem exists.
#[derive(Debug)]
pub(crate) enum ConversionResult {
    Value(PyValue),
    Errors(Vec<PythonInputError>),
}

/// Schema-selected owned data and its diagnostic metadata. No wire format is involved.
#[derive(Debug)]
pub(crate) struct MaterializedInput {
    pub value: PyValue,
    pub origins: Vec<InputOrigin>,
    pub input_errors: Vec<PythonInputError>,
}

/// Opaque source information for one logical input path.
#[derive(Clone, Debug)]
pub(crate) struct InputOrigin {
    pub path: Vec<String>,
    pub source: String,
    pub fallback: bool,
}

#[derive(Debug, Default)]
struct Converter<'py> {
    errors: Vec<PythonInputError>,
    ancestors: HashSet<usize>,
    path: Vec<String>,
    python_hooks: bool,
    origin_getter: Option<Bound<'py, PyAny>>,
    current_origin: Option<Location>,
    origins: Vec<InputOrigin>,
}

#[derive(Clone, Debug)]
struct Location {
    source: String,
    fallback: bool,
}

pub(crate) fn from_python(value: &Bound<'_, PyAny>) -> PyResult<ConversionResult> {
    let mut state = Converter::default();
    let converted = state.convert(value)?;
    Ok(match converted {
        Some(snapshot) if state.errors.is_empty() => ConversionResult::Value(snapshot),
        _ => ConversionResult::Errors(state.errors),
    })
}

/// Load policy for a root occurrence. Name-only entries preserve unknown-key diagnostics.
#[derive(Clone, Copy)]
pub(crate) enum RootLoad {
    Value,
    NameOnly,
    Skip,
}

/// Resolve only selected mapping roots; never iterate mapping items before filtering.
pub(crate) fn materialize_mapping<'py>(
    value: &Bound<'py, PyAny>,
    origin_getter: Option<Bound<'py, PyAny>>,
    select: impl Fn(&str) -> RootLoad,
    previous: Option<&MaterializedInput>,
) -> PyResult<MaterializedInput> {
    let mut state = Converter {
        python_hooks: true,
        origin_getter,
        ..Converter::default()
    };
    let mut converted = Vec::new();
    for key in value.call_method0("keys")?.try_iter()? {
        let key = key?;
        let Ok(name) = key.extract::<String>() else {
            continue;
        };
        match select(&name) {
            RootLoad::Skip => {}
            RootLoad::NameOnly => {
                // Keys can carry a useful source without evaluating the unused value.
                state.path.push(name.clone());
                if let Some(location) = state.origin(&key)? {
                    state.origins.push(InputOrigin {
                        path: state.path.clone(),
                        source: location.source,
                        fallback: false,
                    });
                }
                state.path.pop();
                converted.push((PyValue::String(name), PyValue::Null));
            }
            RootLoad::Value => {
                if let Some(previous) = previous
                    && let Some(child) = previous.value.get(&name)
                {
                    converted.push((PyValue::String(name.clone()), child.clone()));
                    state.origins.extend(
                        previous
                            .origins
                            .iter()
                            .filter(|origin| origin.path.first() == Some(&name))
                            .cloned(),
                    );
                    continue;
                }
                let child = value.get_item(&key)?;
                state.pair(&key, &child, &mut converted)?;
            }
        }
    }
    Ok(MaterializedInput {
        value: PyValue::Dict(converted),
        origins: state.origins,
        input_errors: state.errors,
    })
}

impl Converter<'_> {
    fn error(
        &mut self,
        value: &Bound<'_, PyAny>,
        kind: &str,
        message: &str,
    ) -> PyResult<Option<PyValue>> {
        self.errors.push(PythonInputError {
            path: self.path.clone(),
            kind: kind.to_owned(),
            input_type: value.get_type().fully_qualified_name()?.to_string(),
            message: message.to_owned(),
        });
        Ok(None)
    }

    fn origin(&self, value: &Bound<'_, PyAny>) -> PyResult<Option<Location>> {
        if let Some(getter) = &self.origin_getter {
            let tag = getter.call1((value,))?;
            if tag.is_none() {
                return Ok(None);
            }
            return Ok(Some(Location {
                source: tag.str()?.to_string(),
                fallback: false,
            }));
        }
        // Exact builtins cannot carry legacy Ansible attributes. Keep callbacks
        // above this check: callers may provide origins for ordinary Python data.
        if value.is_none()
            || value.is_exact_instance_of::<PyBool>()
            || value.is_exact_instance_of::<PyInt>()
            || value.is_exact_instance_of::<PyFloat>()
            || value.is_exact_instance_of::<PyString>()
            || value.is_exact_instance_of::<PyDict>()
            || value.is_exact_instance_of::<PyList>()
            || value.is_exact_instance_of::<PyTuple>()
        {
            return Ok(None);
        }
        if let Ok(position) = value.getattr("ansible_pos") {
            let parts: (String, usize, usize) = position.extract()?;
            return Ok(Some(Location {
                source: format!("{}:{}:{}", parts.0, parts.1, parts.2),
                fallback: false,
            }));
        }
        Ok(None)
    }

    fn convert(&mut self, value: &Bound<'_, PyAny>) -> PyResult<Option<PyValue>> {
        self.convert_with_key_origin(value, None)
    }

    fn convert_with_key_origin(
        &mut self,
        value: &Bound<'_, PyAny>,
        key: Option<&Bound<'_, PyAny>>,
    ) -> PyResult<Option<PyValue>> {
        if !self.python_hooks {
            return self.convert_value(value);
        }
        // Most Ansible values carry their own origin. Look up and format a key's
        // location only when it is needed as a fallback for the value.
        let location = if let Some(location) = self.origin(value)? {
            Some(location)
        } else {
            let fallback = match key {
                Some(key) => self.origin(key)?,
                None => None,
            };
            fallback
                .or_else(|| self.current_origin.clone())
                .map(|mut location| {
                    location.fallback = true;
                    location
                })
        };
        if let Some(location) = &location {
            self.origins.push(InputOrigin {
                path: self.path.clone(),
                source: location.source.clone(),
                fallback: location.fallback,
            });
        }
        let previous = std::mem::replace(&mut self.current_origin, location);
        let result = self.convert_value(value);
        self.current_origin = previous;
        result
    }

    fn convert_value(&mut self, value: &Bound<'_, PyAny>) -> PyResult<Option<PyValue>> {
        // Bound recursion before constructing a tree subsequently traversed by Rust.
        if self.path.len() >= 128 {
            return self.error(
                value,
                "recursion_limit",
                "Python input nesting exceeds the limit of 128 levels.",
            );
        }
        if value.is_none() {
            return Ok(Some(PyValue::Null));
        }
        if let Ok(value) = value.cast::<PyBool>() {
            return Ok(Some(PyValue::Bool(value.is_true())));
        }
        if value.is_instance_of::<PyInt>() {
            if let Ok(integer) = value.extract::<i64>() {
                return Ok(Some(PyValue::Int(PyInteger::Small(integer))));
            }
            // Call the builtin descriptor so an int subclass cannot replace its representation.
            let decimal = PyInt::type_object(value.py())
                .getattr("__repr__")?
                .call1((value,))
                .and_then(|representation| representation.extract::<String>());
            return match decimal {
                Ok(decimal) => Ok(Some(PyValue::Int(PyInteger::Big(decimal)))),
                Err(_) => self.error(
                    value,
                    "invalid_integer",
                    "Python integer could not be represented as decimal data.",
                ),
            };
        }
        if let Ok(float) = value.cast::<PyFloat>() {
            let float = float.value();
            return if float.is_finite() {
                Ok(Some(PyValue::Float(float)))
            } else {
                self.error(
                    value,
                    "non_finite_float",
                    "Non-finite floating-point values are unsupported.",
                )
            };
        }
        if value.is_instance_of::<PyString>() {
            return match value.extract::<String>() {
                Ok(string) => Ok(Some(PyValue::String(string))),
                Err(_) => self.error(
                    value,
                    "invalid_string",
                    "Python string is not valid UTF-8 data.",
                ),
            };
        }
        let is_container = value.is_instance_of::<PyDict>()
            || value.is_instance_of::<PyList>()
            || value.is_instance_of::<PyTuple>();
        if !is_container {
            return self.error(
                value,
                "unsupported_type",
                "Expected None, bool, int, float, str, list, tuple, or dict.",
            );
        }
        let identity = value.as_ptr().addr();
        if !self.ancestors.insert(identity) {
            return self.error(
                value,
                "recursive_reference",
                "Recursive Python containers are unsupported.",
            );
        }
        let result = self.container(value);
        self.ancestors.remove(&identity);
        result
    }

    fn pair(
        &mut self,
        key: &Bound<'_, PyAny>,
        child: &Bound<'_, PyAny>,
        converted: &mut Vec<(PyValue, PyValue)>,
    ) -> PyResult<()> {
        self.path.push("<key>".to_owned());
        // The key's origin is used as the child's fallback, not duplicated for every
        // successful key in the path table. Conversion errors still get that location.
        let error_count = self.errors.len();
        let converted_key = self.convert_value(key)?;
        if self.errors.len() != error_count
            && self.python_hooks
            && let Some(location) = self.origin(key)?
        {
            self.origins.push(InputOrigin {
                path: self.path.clone(),
                source: location.source.clone(),
                fallback: false,
            });
        }
        self.path.pop();
        let name = converted_key.as_ref().map_or_else(
            || "<key>".to_owned(),
            |parsed_key| parsed_key.display_key().into_owned(),
        );
        self.path.push(name);
        let child = self.convert_with_key_origin(child, Some(key))?;
        self.path.pop();
        if let (Some(converted_key), Some(child)) = (converted_key, child) {
            converted.push((converted_key, child));
        }
        Ok(())
    }

    fn container(&mut self, value: &Bound<'_, PyAny>) -> PyResult<Option<PyValue>> {
        if let Ok(mapping) = value.cast::<PyDict>() {
            let mut converted = Vec::with_capacity(mapping.len());
            if self.python_hooks {
                // Calling items()/Python iteration invokes Ansible's lazy template hooks.
                // PyDict::iter() and PyList::iter() bypass those overrides.
                for item in value.call_method0("items")?.try_iter()? {
                    let (key, child): (Bound<'_, PyAny>, Bound<'_, PyAny>) = item?.extract()?;
                    self.pair(&key, &child, &mut converted)?;
                }
            } else {
                for (key, child) in mapping.iter() {
                    self.pair(&key, &child, &mut converted)?;
                }
            }
            return Ok(Some(PyValue::Dict(converted)));
        }
        let mut converted = Vec::new();
        if self.python_hooks {
            for (index, child) in value.try_iter()?.enumerate() {
                self.path.push(index.to_string());
                if let Some(child) = self.convert(&child?)? {
                    converted.push(child);
                }
                self.path.pop();
            }
        } else {
            let children = if let Ok(sequence) = value.cast::<PyList>() {
                sequence.iter().collect::<Vec<_>>()
            } else {
                value.cast::<PyTuple>()?.iter().collect::<Vec<_>>()
            };
            for (index, child) in children.into_iter().enumerate() {
                self.path.push(index.to_string());
                if let Some(child) = self.convert(&child)? {
                    converted.push(child);
                }
                self.path.pop();
            }
        }
        Ok(Some(PyValue::List(converted)))
    }
}
