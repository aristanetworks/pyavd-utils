// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Owned Python-shaped values, independent of the Python interpreter.
//!
//! This crate owns the data model, JSON serialization, and storage-neutral schema
//! views. Conversion policy belongs to callers. Validation and merge adapters
//! belong to their respective consumer crates, keeping dependencies acyclic.

#![deny(unused_crate_dependencies)]

use std::borrow::Cow;

mod schema_data_impl;

pub use schema_data_impl::PySchemaMapping;
pub use schema_data_impl::PySchemaSequence;

/// A Python integer, retaining decimal precision outside the signed 64-bit range.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum PyInteger {
    /// An integer representable in 64 signed bits.
    Small(i64),
    /// A canonical decimal integer outside i64, with no leading plus or zeroes.
    Big(String),
}

impl PyInteger {
    /// Return the integer if it fits in 64 signed bits.
    pub fn as_i64(&self) -> Option<i64> {
        match self {
            Self::Small(value) => Some(*value),
            Self::Big(_) => None,
        }
    }

    /// Borrow or format the integer's decimal representation.
    pub fn as_decimal(&self) -> Cow<'_, str> {
        match self {
            Self::Small(value) => Cow::Owned(value.to_string()),
            Self::Big(value) => Cow::Borrowed(value),
        }
    }
}

/// An owned snapshot of supported Python data. Dictionaries retain insertion order.
#[derive(Clone, Debug, PartialEq)]
pub enum PyValue {
    /// Python `None`.
    Null,
    /// A boolean, distinct from Python's integer subtype relationship.
    Bool(bool),
    /// An arbitrary-precision integer.
    Int(PyInteger),
    /// A floating-point value.
    Float(f64),
    /// An owned UTF-8 string.
    String(String),
    /// An ordered sequence.
    List(Vec<Self>),
    /// Ordered dictionary entries, retaining each key as a typed value.
    Dict(Vec<(Self, Self)>),
}

impl PyValue {
    /// Look up a string key without matching other key types by their representation.
    pub fn get(&self, key: &str) -> Option<&Self> {
        match self {
            Self::Dict(values) => find_key(values, key),
            _ => None,
        }
    }

    /// Borrow strings or format scalar values using AVD string coercion.
    pub fn scalar_string(&self) -> Option<Cow<'_, str>> {
        match self {
            Self::String(value) => Some(Cow::Borrowed(value)),
            Self::Int(value) => Some(value.as_decimal()),
            Self::Float(value) => Some(Cow::Owned(zmij::Buffer::new().format(*value).to_owned())),
            Self::Bool(value) => Some(Cow::Borrowed(if *value { "True" } else { "False" })),
            _ => None,
        }
    }

    /// A path-friendly key representation, separate from string-only schema lookup.
    pub fn display_key(&self) -> Cow<'_, str> {
        match self {
            Self::String(value) => Cow::Borrowed(value),
            Self::Int(value) => value.as_decimal(),
            Self::Float(value) => Cow::Owned(value.to_string()),
            Self::Bool(value) => Cow::Borrowed(if *value { "true" } else { "false" }),
            Self::Null => Cow::Borrowed("null"),
            Self::List(_) | Self::Dict(_) => Cow::Borrowed("<complex key>"),
        }
    }
}

fn find_key<'a>(values: &'a [(PyValue, PyValue)], key: &str) -> Option<&'a PyValue> {
    values.iter().find_map(|(candidate, value)| {
        matches!(candidate, PyValue::String(candidate) if candidate == key).then_some(value)
    })
}

/// JSON object keys are strings; preserve large integers' exact decimal text at this boundary.
struct JsonKey<'a>(&'a PyValue);

impl serde::Serialize for JsonKey<'_> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        match self.0 {
            PyValue::Int(PyInteger::Big(value)) => serializer.serialize_str(value),
            value => value.serialize(serializer),
        }
    }
}

impl serde::Serialize for PyValue {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        match self {
            Self::Null => serializer.serialize_none(),
            Self::Bool(value) => serializer.serialize_bool(*value),
            Self::Int(PyInteger::Small(value)) => serializer.serialize_i64(*value),
            Self::Int(PyInteger::Big(value)) => value
                .parse::<serde_json::Number>()
                .map_err(serde::ser::Error::custom)?
                .serialize(serializer),
            Self::Float(value) => serializer.serialize_f64(*value),
            Self::String(value) => serializer.serialize_str(value),
            Self::List(values) => serializer.collect_seq(values),
            Self::Dict(values) => serializer.collect_map(
                values
                    .as_slice()
                    .iter()
                    .map(|(key, value)| (JsonKey(key), value)),
            ),
        }
    }
}
