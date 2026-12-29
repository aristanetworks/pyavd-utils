// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Merge adapters for owned Python-shaped values, without interpreter dependencies.
use std::borrow::Cow;

use pyvalue::PyInteger;
use pyvalue::PyValue;
use validation::feedback::SourceSpan;

use crate::MergeBackend;
use crate::MergeableEntry;
use crate::MergeableItem;
use crate::MergeableValue;
use crate::SemanticValue;

impl MergeableValue for PyValue {
    type Entry = (Self, Self);
    type Item = Self;
    type Identity = SemanticValue;
    fn take_mapping(&mut self) -> Option<Vec<Self::Entry>> {
        match self {
            Self::Dict(values) => Some(std::mem::take(values)),
            _ => None,
        }
    }
    fn set_mapping(&mut self, entries: Vec<Self::Entry>) {
        *self = Self::Dict(entries);
    }
    fn take_sequence(&mut self) -> Option<Vec<Self>> {
        match self {
            Self::List(values) => Some(std::mem::take(values)),
            _ => None,
        }
    }
    fn set_sequence(&mut self, items: Vec<Self>) {
        *self = Self::List(items);
    }
    fn visit_sequence(&self, visitor: &mut impl FnMut(usize, &Self)) {
        if let Self::List(values) = self {
            for (index, value) in values.iter().enumerate() {
                visitor(index, value);
            }
        }
    }
    fn is_mapping(&self) -> bool {
        matches!(self, Self::Dict(_))
    }
    fn is_sequence(&self) -> bool {
        matches!(self, Self::List(_))
    }
    fn child_identity(&self, key: &str) -> Option<SemanticValue> {
        self.get(key).map(SemanticValue::from)
    }
    fn identity(&self) -> SemanticValue {
        self.into()
    }
}
impl MergeableEntry for (PyValue, PyValue) {
    type Value = PyValue;
    type Key = SemanticValue;
    fn key(&self) -> SemanticValue {
        (&self.0).into()
    }
    fn key_name(&self) -> Option<&str> {
        match &self.0 {
            PyValue::String(key) => Some(key),
            _ => None,
        }
    }
    fn value(&self) -> &PyValue {
        &self.1
    }
    fn value_mut(&mut self) -> &mut PyValue {
        &mut self.1
    }
    fn take_value(&mut self) -> PyValue {
        std::mem::replace(&mut self.1, PyValue::Null)
    }
}
impl MergeableItem for PyValue {
    type Value = Self;
    fn value(&self) -> &Self {
        self
    }
    fn value_mut(&mut self) -> &mut Self {
        self
    }
    fn into_value(self) -> Self {
        self
    }
}
impl MergeBackend for PyValue {
    type Key = Self;
    type Element = Self;
    type Entries<'a> = std::iter::Map<
        std::slice::Iter<'a, (Self, Self)>,
        fn(&'a (Self, Self)) -> (&'a Self, &'a Self),
    >;
    type Elements<'a> =
        std::iter::Map<std::slice::Iter<'a, Self>, fn(&'a Self) -> (&'a Self, &'a Self)>;
    fn borrowed_str(&self) -> Option<&str> {
        match self {
            Self::String(value) => Some(value),
            _ => None,
        }
    }
    fn entries(&self) -> Self::Entries<'_> {
        let values = match self {
            Self::Dict(values) => values.as_slice(),
            _ => &[],
        };
        values.iter().map(|(key, value)| (key, value))
    }
    fn elements(&self) -> Self::Elements<'_> {
        let values = match self {
            Self::List(values) => values.as_slice(),
            _ => &[],
        };
        values.iter().map(|value| (value, value))
    }
    fn get_child(&self, key: &str) -> Option<&Self> {
        self.get(key)
    }
    fn key_name(key: &Self) -> Option<&str> {
        key.borrowed_str()
    }
    fn display_key(key: &Self) -> Cow<'_, str> {
        key.display_key()
    }
    fn key_identity(key: &Self) -> SemanticValue {
        key.into()
    }
    fn key_source(_key: &Self) -> Option<&str> {
        None
    }
    fn key_span(_key: &Self) -> Option<SourceSpan> {
        None
    }
    fn make_null(&self) -> Self {
        Self::Null
    }
    fn make_bool(&self, value: bool) -> Self {
        Self::Bool(value)
    }
    fn make_int(&self, value: i64) -> Self {
        Self::Int(PyInteger::Small(value))
    }
    fn make_str(&self, value: String) -> Self {
        Self::String(value)
    }
    fn empty_mapping(&self) -> Self {
        Self::Dict(Vec::new())
    }
    fn empty_sequence(&self) -> Self {
        Self::List(Vec::new())
    }
}
