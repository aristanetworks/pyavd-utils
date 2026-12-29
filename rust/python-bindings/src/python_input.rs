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

#[derive(Debug, Default)]
struct Converter {
    errors: Vec<PythonInputError>,
    ancestors: HashSet<usize>,
    path: Vec<String>,
}

pub(crate) fn from_python(value: &Bound<'_, PyAny>) -> PyResult<ConversionResult> {
    let mut state = Converter::default();
    let converted = state.convert(value)?;
    Ok(match converted {
        Some(snapshot) if state.errors.is_empty() => ConversionResult::Value(snapshot),
        _ => ConversionResult::Errors(state.errors),
    })
}

impl Converter {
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

    fn convert(&mut self, value: &Bound<'_, PyAny>) -> PyResult<Option<PyValue>> {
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
        let converted_key = self.convert(key)?;
        self.path.pop();
        let name = converted_key.as_ref().map_or_else(
            || "<key>".to_owned(),
            |parsed_key| parsed_key.display_key().into_owned(),
        );
        self.path.push(name);
        let child = self.convert(child)?;
        self.path.pop();
        if let (Some(converted_key), Some(child)) = (converted_key, child) {
            converted.push((converted_key, child));
        }
        Ok(())
    }

    fn container(&mut self, value: &Bound<'_, PyAny>) -> PyResult<Option<PyValue>> {
        if let Ok(mapping) = value.cast::<PyDict>() {
            let mut converted = Vec::with_capacity(mapping.len());
            for (key, child) in mapping.iter() {
                self.pair(&key, &child, &mut converted)?;
            }
            return Ok(Some(PyValue::Dict(converted)));
        }
        let mut converted = Vec::new();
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
        Ok(Some(PyValue::List(converted)))
    }
}
