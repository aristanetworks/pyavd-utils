// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use serde_json::Value;
use yaml_parser::Node;
use yaml_parser::Value as YamlValue;

/// Metadata-free identity used by the JSON and YAML merge adapters.
///
/// Mapping order is ignored; sequence order is significant. YAML mapping keys retain parsed
/// types recursively. Other numeric equality follows Python: booleans and integral floats
/// compare equal to the corresponding integer. YAML spans, source identifiers, tags, anchors,
/// and comments do not participate in comparison.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SemanticValue(Identity);

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum Identity {
    Null,
    Bool(bool),
    Integer(String),
    Float(u64),
    String(String),
    Sequence(Vec<SemanticValue>),
    Mapping(Vec<(SemanticValue, SemanticValue)>),
}

impl SemanticValue {
    pub(crate) fn sequence(items: Vec<Self>) -> Self {
        Self(Identity::Sequence(items))
    }
    pub(crate) fn string(value: &str) -> Self {
        Self(Identity::String(value.to_owned()))
    }

    /// Compare YAML keys without applying Python numeric equality, including inside complex keys.
    pub(crate) fn yaml_key(value: &Node<'_>) -> Self {
        match &value.value {
            YamlValue::Null => Self(Identity::Null),
            YamlValue::Bool(value) => Self(Identity::Bool(*value)),
            YamlValue::Int(value) => {
                Self(Identity::Integer(value.to_decimal_string().into_owned()))
            }
            YamlValue::Float(value) => {
                // YAML float zero has one canonical form, regardless of its parsed sign.
                let value = f64::from(*value);
                Self(Identity::Float(if value == 0.0 {
                    0.0_f64.to_bits()
                } else {
                    value.to_bits()
                }))
            }
            YamlValue::String(value) => Self::string(value),
            YamlValue::Sequence(items) => Self::sequence(
                items
                    .iter()
                    .map(|item| Self::yaml_key(&item.node))
                    .collect(),
            ),
            YamlValue::Mapping(pairs) => Self::mapping(
                pairs
                    .iter()
                    .map(|pair| (Self::yaml_key(&pair.key), Self::yaml_key(&pair.value)))
                    .collect(),
            ),
        }
    }

    fn float(value: f64) -> Self {
        if value.is_finite() && value.fract() == 0.0 {
            // Formatting the actual float avoids rounding large integers through f64 before
            // comparing them. In particular, 2**53 + 1 must not equal float(2**53).
            let integer = if value == 0.0 {
                "0".to_owned()
            } else {
                format!("{value:.0}")
            };
            Self(Identity::Integer(integer))
        } else {
            Self(Identity::Float(value.to_bits()))
        }
    }

    pub(crate) fn mapping(mut pairs: Vec<(Self, Self)>) -> Self {
        pairs.sort_unstable();
        Self(Identity::Mapping(pairs))
    }
}

impl From<&pyvalue::PyValue> for SemanticValue {
    fn from(value: &pyvalue::PyValue) -> Self {
        use pyvalue::PyValue;
        match value {
            PyValue::Null => Self(Identity::Null),
            PyValue::Bool(value) => Self(Identity::Integer(u8::from(*value).to_string())),
            PyValue::Int(value) => Self(Identity::Integer(value.as_decimal().into_owned())),
            PyValue::Float(value) => Self::float(*value),
            PyValue::String(value) => Self::string(value),
            PyValue::List(values) => Self::sequence(values.iter().map(Self::from).collect()),
            PyValue::Dict(values) => Self::mapping(
                values
                    .iter()
                    .map(|(key, child)| (Self::from(key), Self::from(child)))
                    .collect(),
            ),
        }
    }
}

impl From<&Value> for SemanticValue {
    fn from(value: &Value) -> Self {
        match value {
            Value::Null => Self(Identity::Null),
            Value::Bool(value) => Self(Identity::Integer(u8::from(*value).to_string())),
            Value::Number(value) => {
                let text = value.to_string();
                if !text.contains(['.', 'e', 'E']) {
                    Self(Identity::Integer(if text == "-0" {
                        "0".to_owned()
                    } else {
                        text
                    }))
                } else if let Some(float) = value.as_f64() {
                    Self::float(float)
                } else {
                    Self(Identity::Integer(text))
                }
            }
            Value::String(value) => Self(Identity::String(value.clone())),
            Value::Array(items) => Self(Identity::Sequence(items.iter().map(Self::from).collect())),
            Value::Object(pairs) => Self::mapping(
                pairs
                    .iter()
                    .map(|(key, child)| (Self(Identity::String(key.clone())), Self::from(child)))
                    .collect(),
            ),
        }
    }
}

impl From<&Node<'_>> for SemanticValue {
    fn from(value: &Node<'_>) -> Self {
        match &value.value {
            YamlValue::Null => Self(Identity::Null),
            YamlValue::Bool(value) => Self(Identity::Integer(u8::from(*value).to_string())),
            YamlValue::Int(value) => {
                Self(Identity::Integer(value.to_decimal_string().into_owned()))
            }
            YamlValue::Float(value) => Self::float(**value),
            YamlValue::String(value) => Self(Identity::String(value.to_string())),
            YamlValue::Sequence(items) => Self(Identity::Sequence(
                items.iter().map(|item| Self::from(&item.node)).collect(),
            )),
            YamlValue::Mapping(pairs) => Self::mapping(
                pairs
                    .iter()
                    .map(|pair| (Self::yaml_key(&pair.key), Self::from(&pair.value)))
                    .collect(),
            ),
        }
    }
}
