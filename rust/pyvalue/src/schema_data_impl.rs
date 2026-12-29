// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Storage-neutral schema views for Python-shaped values.

use std::borrow::Cow;

use schema_data::SchemaDataMapping;
use schema_data::SchemaDataSequence;
use schema_data::SchemaDataValue;

use crate::PyValue;
use crate::find_key;

impl<'a> SchemaDataValue<'a> for &'a PyValue {
    type Mapping = PySchemaMapping<'a>;
    type Sequence = PySchemaSequence<'a>;

    fn as_mapping(self) -> Option<Self::Mapping> {
        if let PyValue::Dict(values) = self {
            Some(PySchemaMapping::new(values))
        } else {
            None
        }
    }
    fn as_sequence(self) -> Option<Self::Sequence> {
        if let PyValue::List(values) = self {
            Some(PySchemaSequence(values))
        } else {
            None
        }
    }
    fn as_str(self) -> Option<&'a str> {
        if let PyValue::String(value) = self {
            Some(value)
        } else {
            None
        }
    }
    fn as_scalar_string(self) -> Option<Cow<'a, str>> {
        self.scalar_string()
    }
}

/// A borrowed dictionary for schema navigation.
#[derive(Clone, Copy, Debug)]
pub struct PySchemaMapping<'a>(&'a [(PyValue, PyValue)]);

impl<'a> PySchemaMapping<'a> {
    /// Borrow ordered dictionary entries for string-keyed schema navigation.
    pub fn new(entries: &'a [(PyValue, PyValue)]) -> Self {
        Self(entries)
    }
}

impl<'a> SchemaDataMapping<'a> for PySchemaMapping<'a> {
    type Value = &'a PyValue;
    type Keys = std::iter::FilterMap<
        std::slice::Iter<'a, (PyValue, PyValue)>,
        fn(&'a (PyValue, PyValue)) -> Option<Cow<'a, str>>,
    >;

    fn get(&self, key: &str) -> Option<Self::Value> {
        find_key(self.0, key)
    }
    fn keys(&self) -> Self::Keys {
        self.0.iter().filter_map(|(key, _)| match key {
            PyValue::String(key) => Some(Cow::Borrowed(key.as_str())),
            _ => None,
        })
    }
}

/// A borrowed list for schema navigation.
#[derive(Clone, Copy, Debug)]
pub struct PySchemaSequence<'a>(&'a [PyValue]);

impl<'a> SchemaDataSequence<'a> for PySchemaSequence<'a> {
    type Value = &'a PyValue;
    type Iter = std::slice::Iter<'a, PyValue>;
    fn iter(&self) -> Self::Iter {
        self.0.iter()
    }
}

#[cfg(test)]
mod tests {
    use schema_data::SchemaDataMapping as _;
    use schema_data::SchemaDataValue;

    use crate::PyValue;

    #[test]
    fn schema_navigation_branches_through_lists() {
        let input = PyValue::Dict(
            [(
                PyValue::String("groups".to_owned()),
                PyValue::List(vec![
                    PyValue::Dict(
                        [(
                            PyValue::String("name".to_owned()),
                            PyValue::String("first".to_owned()),
                        )]
                        .into_iter()
                        .collect(),
                    ),
                    PyValue::Dict(
                        [(
                            PyValue::String("name".to_owned()),
                            PyValue::String("second".to_owned()),
                        )]
                        .into_iter()
                        .collect(),
                    ),
                ]),
            )]
            .into_iter()
            .collect(),
        );
        let mapping = SchemaDataValue::as_mapping(&input).unwrap();
        let found =
            SchemaDataValue::walk(mapping.get("groups").unwrap(), ["name"].into_iter(), None);
        assert_eq!(found.len(), 1); // Without trails, schema-data retains the last matching value.
        assert_eq!(
            SchemaDataValue::as_str(*found.values().next().unwrap()),
            Some("second")
        );
        let mut trail = Vec::new();
        let with_trails = SchemaDataValue::walk(
            mapping.get("groups").unwrap(),
            ["name"].into_iter(),
            Some(&mut trail),
        );
        assert_eq!(with_trails.len(), 2);
    }
}
