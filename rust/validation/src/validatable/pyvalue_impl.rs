// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Validation adapters for the independently owned Python-shaped value backend.

use std::borrow::Cow;

use pyvalue::PyInteger;
use pyvalue::PySchemaMapping;
use pyvalue::PyValue;
use schema_data::SchemaDataMapping;

use crate::ValidatableMapping;
use crate::ValidatableMappingPair;
use crate::ValidatableSequence;
use crate::ValidatableSequenceItem;
use crate::ValidatableValue;
use crate::feedback::Type;
use crate::feedback::Value as FeedbackValue;
use crate::validatable::integral_float_to_i64;

impl ValidatableValue for PyValue {
    type View<'a> = &'a Self;
    type Mapping<'a> = &'a Vec<(Self, Self)>;
    type Sequence<'a> = &'a Vec<Self>;
    type Coerced = Self;
    type CoercedMappingItem = (Self, Self);
    type CoercedSequenceItem = Self;

    fn is_null(&self) -> bool {
        matches!(self, Self::Null)
    }
    fn is_str(&self) -> bool {
        matches!(self, Self::String(_))
    }
    fn is_int(&self) -> bool {
        matches!(self, Self::Int(_))
    }
    fn is_bool(&self) -> bool {
        matches!(self, Self::Bool(_))
    }
    fn is_float(&self) -> bool {
        matches!(self, Self::Float(_))
    }

    fn as_str(&self) -> Option<Cow<'_, str>> {
        self.scalar_string()
    }

    fn as_i64(&self) -> Option<i64> {
        match self {
            Self::Int(value) => value.as_i64(),
            Self::Float(value) => integral_float_to_i64(*value),
            Self::String(value) => value.parse().ok(),
            Self::Bool(value) => Some(i64::from(*value)),
            _ => None,
        }
    }

    fn as_bool(&self) -> Option<bool> {
        if let Self::Bool(value) = self {
            Some(*value)
        } else {
            None
        }
    }

    fn as_mapping(&self) -> Option<Self::Mapping<'_>> {
        if let Self::Dict(value) = self {
            Some(value)
        } else {
            None
        }
    }

    fn as_sequence(&self) -> Option<Self::Sequence<'_>> {
        if let Self::List(value) = self {
            Some(value)
        } else {
            None
        }
    }

    fn get(&self, key: &str) -> Option<&Self> {
        PyValue::get(self, key)
    }

    fn value_type(&self) -> Type {
        match self {
            Self::Null => Type::Null,
            Self::Bool(_) => Type::Bool,
            Self::Int(_) => Type::Int,
            Self::Float(_) => Type::Float,
            Self::String(_) => Type::Str,
            Self::List(_) => Type::List,
            Self::Dict(_) => Type::Dict,
        }
    }

    fn to_feedback_value(&self) -> FeedbackValue {
        match self {
            Self::Null => FeedbackValue::Null(),
            Self::Bool(value) => FeedbackValue::Bool(*value),
            Self::Int(PyInteger::Small(value)) => FeedbackValue::Int(*value),
            Self::Int(PyInteger::Big(value)) | Self::String(value) => {
                FeedbackValue::Str(value.clone())
            }
            Self::Float(value) => FeedbackValue::Float(*value),
            Self::List(values) => {
                FeedbackValue::List(values.iter().map(Self::to_feedback_value).collect())
            }
            Self::Dict(values) => FeedbackValue::Dict(
                values
                    .as_slice()
                    .iter()
                    .map(|(key, value)| (key.display_key().into_owned(), value.to_feedback_value()))
                    .collect(),
            ),
        }
    }

    fn coerce_null(&self) -> Self {
        Self::Null
    }
    fn coerce_bool(&self, value: bool) -> Self {
        Self::Bool(value)
    }
    fn coerce_int(&self, value: i64) -> Self {
        Self::Int(PyInteger::Small(value))
    }
    fn coerce_str(&self, value: Cow<'_, str>) -> Self {
        Self::String(value.into_owned())
    }
    fn coerce_sequence(&self, items: Vec<Self>) -> Self {
        Self::List(items)
    }
    fn coerce_mapping(&self, items: Vec<(Self, Self)>) -> Self {
        Self::Dict(items)
    }
    fn clone_to_coerced(&self) -> Self {
        self.clone()
    }
}

impl<'a> ValidatableMapping<'a> for &'a Vec<(PyValue, PyValue)> {
    type Value = PyValue;
    type SchemaDataMapping<'s>
        = PySchemaMapping<'s>
    where
        Self: 's;
    type Pair = PyMapPair<'a>;
    type Iter = PyMapIter<'a>;

    fn get(&self, key: &str) -> Option<&'a PyValue> {
        SchemaDataMapping::get(&PySchemaMapping::new(self), key)
    }
    fn as_schema_data_mapping(&self) -> Self::SchemaDataMapping<'_> {
        PySchemaMapping::new(self)
    }
    fn contains_key(&self, key: &str) -> bool {
        SchemaDataMapping::get(&PySchemaMapping::new(self), key).is_some()
    }
    fn iter(&self) -> Self::Iter {
        PyMapIter(self.as_slice().iter())
    }
    fn len(&self) -> usize {
        Vec::len(self)
    }
}

/// Iterator over Python dictionary entries during validation.
#[derive(Debug)]
pub struct PyMapIter<'a>(std::slice::Iter<'a, (PyValue, PyValue)>);

impl<'a> Iterator for PyMapIter<'a> {
    type Item = PyMapPair<'a>;
    fn next(&mut self) -> Option<Self::Item> {
        self.0.next().map(|(key, value)| PyMapPair { key, value })
    }
    fn size_hint(&self) -> (usize, Option<usize>) {
        self.0.size_hint()
    }
}
impl ExactSizeIterator for PyMapIter<'_> {}

/// A borrowed dictionary entry during validation.
#[derive(Debug)]
pub struct PyMapPair<'a> {
    key: &'a PyValue,
    value: &'a PyValue,
}

impl<'a> ValidatableMappingPair<'a> for PyMapPair<'a> {
    type Value = PyValue;
    fn schema_key(&self) -> Option<Cow<'a, str>> {
        match self.key {
            PyValue::String(key) => Some(Cow::Borrowed(key)),
            _ => None,
        }
    }
    fn display_key(&self) -> Cow<'a, str> {
        self.key.display_key()
    }
    fn value(&self) -> &'a PyValue {
        self.value
    }
    fn coerced_item(&self, value: PyValue) -> (PyValue, PyValue) {
        (self.key.clone(), value)
    }
}

impl<'a> ValidatableSequence<'a> for &'a Vec<PyValue> {
    type Value = PyValue;
    type Item = &'a PyValue;
    type Iter = std::slice::Iter<'a, PyValue>;
    fn iter(&self) -> Self::Iter {
        <[PyValue]>::iter(self)
    }
    fn len(&self) -> usize {
        Vec::len(self)
    }
}

impl<'a> ValidatableSequenceItem<'a> for &'a PyValue {
    type Value = PyValue;
    fn value(&self) -> &'a PyValue {
        self
    }
    fn coerced_item(&self, value: PyValue) -> PyValue {
        value
    }
}

#[cfg(test)]
mod tests {
    use avdschema::SchemaName;
    use avdschema::Store;
    use schema_data::SchemaDataMapping as _;
    use schema_data::SchemaDataValue;

    use super::PyInteger;
    use super::PyValue;
    use crate::Configuration;
    use crate::StoreValidate as _;
    use crate::ValidatableValue as _;
    use crate::feedback::ErrorIssue;
    use crate::feedback::Violation;

    #[test]
    fn validates_and_coerces_owned_data_without_mutating_input() {
        let store = Store::from_json(r#"{"cv_deploy":{"type":"dict","keys":{"number":{"type":"int"},"items":{"type":"list","items":{"type":"str"}}}}}"#).unwrap();
        let input = PyValue::Dict(
            [
                (
                    PyValue::String("number".to_owned()),
                    PyValue::String("42".to_owned()),
                ),
                (
                    PyValue::String("items".to_owned()),
                    PyValue::List(vec![PyValue::Bool(true), PyValue::Float(1.0)]),
                ),
            ]
            .into_iter()
            .collect(),
        );
        let output = store
            .validate_value(
                &input,
                SchemaName::CvDeploy,
                Some(&Configuration {
                    return_coerced_data: true,
                    ..Default::default()
                }),
            )
            .unwrap();
        assert_eq!(output.result.errors, []);
        let output = output.coerced.unwrap();
        assert_eq!(
            output.get("number"),
            Some(&PyValue::Int(PyInteger::Small(42)))
        );
        assert_eq!(
            output.get("items"),
            Some(&PyValue::List(vec![
                PyValue::String("True".to_owned()),
                PyValue::String("1.0".to_owned())
            ]))
        );
        assert_eq!(input.get("number"), Some(&PyValue::String("42".to_owned())));
    }

    #[test]
    fn reports_large_integer_range_without_losing_decimal_precision() {
        let store =
            Store::from_json(r#"{"cv_deploy":{"type":"dict","keys":{"number":{"type":"int"}}}}"#)
                .unwrap();
        let decimal = "1234567890123456789012345678901234567890";
        let input = PyValue::Dict(
            [(
                PyValue::String("number".to_owned()),
                PyValue::Int(PyInteger::Big(decimal.to_owned())),
            )]
            .into_iter()
            .collect(),
        );
        let output = store
            .validate_value(&input, SchemaName::CvDeploy, None)
            .unwrap();
        assert_eq!(output.result.errors.len(), 1);
        assert!(output.result.errors[0].issue.to_string().contains(decimal));
    }

    #[test]
    fn resolves_and_conforms_dynamic_root_keys() {
        let store = Store::from_json(r#"{"eos_config":{"type":"dict"},"avd_design":{"type":"dict","keys":{"node_type_keys":{"type":"list","items":{"type":"dict","keys":{"key":{"type":"str"}}}}},"dynamic_keys":{"node_type_keys.key":{"type":"int"}}}}"#).unwrap();
        let input = PyValue::Dict(
            [
                (
                    PyValue::String("node_type_keys".to_owned()),
                    PyValue::List(vec![PyValue::Dict(
                        [(
                            PyValue::String("key".to_owned()),
                            PyValue::String("dynamic".to_owned()),
                        )]
                        .into_iter()
                        .collect(),
                    )]),
                ),
                (
                    PyValue::String("dynamic".to_owned()),
                    PyValue::String("42".to_owned()),
                ),
            ]
            .into_iter()
            .collect(),
        );
        let output = store
            .validate_value(
                &input,
                SchemaName::AvdDesign,
                Some(&Configuration {
                    return_coerced_data: true,
                    ..Default::default()
                }),
            )
            .unwrap();
        assert_eq!(output.result.errors, []);
        assert_eq!(
            output.coerced.unwrap().get("dynamic"),
            Some(&PyValue::Int(PyInteger::Small(42)))
        );
    }

    #[test]
    fn retains_typed_keys_through_validation_and_coercion() {
        let store = Store::from_json(
            r#"{"cv_deploy":{"type":"dict","allow_other_keys":true,"keys":{"123":{"type":"str"}}}}"#,
        ).unwrap();
        let input = PyValue::Dict(vec![
            (PyValue::Int(PyInteger::Small(123)), PyValue::Bool(true)),
            (
                PyValue::String("123".to_owned()),
                PyValue::Int(PyInteger::Small(42)),
            ),
            (PyValue::Null, PyValue::String("null key".to_owned())),
            (PyValue::List(vec![PyValue::Bool(true)]), PyValue::Null),
        ]);
        let output = store
            .validate_value(
                &input,
                SchemaName::CvDeploy,
                Some(&Configuration {
                    return_coerced_data: true,
                    ..Default::default()
                }),
            )
            .unwrap();
        assert_eq!(output.result.errors, []);
        let mut expected = crate::ValidatableValue::as_mapping(&input).unwrap().clone();
        expected[1].1 = PyValue::String("42".to_owned());
        assert_eq!(output.coerced, Some(PyValue::Dict(expected)));
        assert_eq!(input.get("123"), Some(&PyValue::Int(PyInteger::Small(42))));
        let mapping = SchemaDataValue::as_mapping(&input).unwrap();
        assert_eq!(mapping.keys().collect::<Vec<_>>(), ["123"]);
    }

    #[test]
    fn non_string_key_does_not_match_a_string_schema_key() {
        let store = Store::from_json(
            r#"{"cv_deploy":{"type":"dict","keys":{"123":{"type":"str","required":true}}}}"#,
        )
        .unwrap();
        let input = PyValue::Dict(vec![(
            PyValue::Int(PyInteger::Small(123)),
            PyValue::Bool(true),
        )]);
        let output = store
            .validate_value(&input, SchemaName::CvDeploy, None)
            .unwrap();
        assert_eq!(output.result.errors.len(), 2);
        assert!(input.get("123").is_none());
        assert!(output.result.errors.iter().any(|error| matches!(
            &error.issue,
            ErrorIssue::Violation(Violation::MissingRequiredKey { key }) if key == "123"
        )));
        assert!(output.result.errors.iter().any(|error| {
            let path: Vec<String> = error.path.clone().into();
            path == ["123"]
                && matches!(
                    &error.issue,
                    ErrorIssue::Violation(Violation::UnexpectedKey())
                )
        }));
    }

    #[test]
    fn integer_coercion_rejects_non_integral_and_out_of_range_floats() {
        assert_eq!(PyValue::Float(1.0).as_i64(), Some(1));
        assert_eq!(PyValue::Float(1.5).as_i64(), None);
        assert_eq!(PyValue::Float(2.0_f64.powi(63)).as_i64(), None);
        assert_eq!(PyValue::Bool(true).as_i64(), Some(1));
        assert!(!PyValue::Bool(true).is_int());
    }
}
