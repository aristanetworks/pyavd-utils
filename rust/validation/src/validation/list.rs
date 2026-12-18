// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::borrow::Borrow as _;
use std::collections::HashMap;
use std::collections::hash_map::Entry;
use std::hash::Hash;

use avdschema::ListView;
use avdschema::SchemaView;

use super::NodeValidation;
use super::conformance::invalid_type;
use super::str::lowercase_if_changed;
use crate::context::Context;
use crate::context::ValidationState;
use crate::context::ValueLocation;
use crate::feedback::Type;
use crate::feedback::Violation;
use crate::validatable::ValidatableSequence;
use crate::validatable::ValidatableSequenceItem as _;
use crate::validatable::ValidatableValue;

/// Check list structure. Identity checks use [`validate_primary_key_uniqueness`]
/// and [`validate_item_conformance`] at their existing traversal points.
///
/// Returns [`NodeValidation::Valid`] with a sequence view when traversal may
/// continue, [`NodeValidation::Null`] for an accepted null, or
/// [`NodeValidation::Invalid`] after recording an invalid-type diagnostic.
pub(crate) fn validate_conformance<'a, V: ValidatableValue>(
    _schema: ListView<'_>,
    value: &'a V,
    ctx: &mut Context,
    state: &mut ValidationState<'_>,
) -> NodeValidation<V::Sequence<'a>> {
    if let Some(sequence) = value.as_sequence() {
        NodeValidation::Valid(sequence)
    } else {
        invalid_type(value, ctx, state, Type::List)
    }
}

/// Validate list-item structure before recursively validating the item body.
pub(crate) fn validate_item_conformance<V: ValidatableValue>(
    schema: ListView<'_>,
    item: &V,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    validate_item_primary_key(schema, item, ctx, state);
}

/// Check resolved collection bounds and all enabled uniqueness constraints.
///
/// The combined walker calls this before visiting items. Primary keys are compared
/// after conversion; additional unique keys still use the input values.
pub(crate) fn validate_consistency<'a, V: ValidatableValue, S: ValidatableSequence<'a>>(
    schema: ListView<'_>,
    value: &V,
    input: &S,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    validate_min_length(schema, value, input, ctx, state);
    validate_max_length(schema, value, input, ctx, state);
    for unique_key in schema.unique_keys().into_iter().flatten() {
        validate_unique_key(unique_key, input, ctx, state);
    }
    validate_primary_key_uniqueness(schema, input, ctx, state);
}

/// Check primary-key uniqueness within a list, honoring `allow_duplicate_primary_key`.
///
/// Both passes compare scalar keys by their coerced value, even when the
/// caller does not request coerced output.
pub(crate) fn validate_primary_key_uniqueness<'a, S: ValidatableSequence<'a>>(
    schema: ListView<'_>,
    input: &S,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    let Some(primary_key) = schema
        .primary_key()
        .filter(|_| !schema.allow_duplicate_primary_key())
    else {
        return;
    };
    let key_schema = match schema.items() {
        Some(SchemaView::Dict(items)) => items.key(primary_key),
        _ => None,
    };
    let mut seen_items = HashMap::new();
    for (index, item) in input.iter().enumerate() {
        let item_view = item.value();
        if let Some(key_view) = item_view.borrow().get(primary_key)
            && let Some(key) = coerce_primary_key(key_schema, key_view.borrow())
        {
            let location = ValueLocation::new(
                vec![index.to_string(), primary_key.to_owned()],
                key_view.borrow(),
            );
            record_unique_value(&mut seen_items, key, location, ctx, state);
        }
    }
}

#[derive(PartialEq, Eq, Hash)]
enum PrimaryKey {
    Bool(bool),
    Int(i64),
    Str(String),
}

/// Convert a directly looked up key without emitting diagnostics or building output.
/// The item validator reports missing keys and invalid values.
fn coerce_primary_key<V: ValidatableValue>(
    schema: Option<SchemaView<'_>>,
    value: &V,
) -> Option<PrimaryKey> {
    match schema {
        Some(SchemaView::Bool(_)) => value.as_bool().map(PrimaryKey::Bool),
        Some(SchemaView::Int(_)) => value.as_i64().map(PrimaryKey::Int),
        Some(SchemaView::Str(schema)) => value.as_str().map(|text| {
            PrimaryKey::Str(
                lowercase_if_changed(schema, &text).unwrap_or_else(|| text.into_owned()),
            )
        }),
        None => value
            .as_str()
            .map(|text| PrimaryKey::Str(text.into_owned())),
        Some(SchemaView::Dict(_) | SchemaView::List(_) | SchemaView::AvdDesignRoot(_)) => None,
    }
}

fn validate_min_length<'a, V: ValidatableValue, S: ValidatableSequence<'a>>(
    schema: ListView<'_>,
    value: &V,
    input: &S,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    if let Some(min_length) = schema.min_length() {
        let length = input.len() as u64;
        if min_length > length {
            ctx.add_error_for(
                state,
                value,
                Violation::LengthBelowMinimum {
                    minimum: min_length,
                    found: length,
                },
            );
        }
    }
}

fn validate_max_length<'a, V: ValidatableValue, S: ValidatableSequence<'a>>(
    schema: ListView<'_>,
    value: &V,
    input: &S,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    if let Some(max_length) = schema.max_length() {
        let length = input.len() as u64;
        if max_length < length {
            ctx.add_error_for(
                state,
                value,
                Violation::LengthAboveMaximum {
                    maximum: max_length,
                    found: length,
                },
            );
        }
    }
}

fn validate_item_primary_key<V: ValidatableValue>(
    schema: ListView<'_>,
    item: &V,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    if let Some(primary_key) = schema.primary_key()
        && item
            .get(primary_key)
            .is_none_or(|value| value.borrow().is_null())
    {
        ctx.add_error_for(
            state,
            item,
            Violation::MissingRequiredKey {
                key: primary_key.to_owned(),
            },
        );
    }
}

fn validate_unique_key<'a, S: ValidatableSequence<'a>>(
    unique_key: &str,
    items: &S,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    // Retain diagnostic locations rather than references into temporary views.
    let mut seen_items: HashMap<String, ValueLocation> = HashMap::new();

    for (i, item) in items.iter().enumerate() {
        item.value()
            .borrow()
            .walk_path(unique_key, &mut |trail_suffix, value| {
                let mut trail = vec![i.to_string()];
                trail.extend_from_slice(trail_suffix);
                let location = ValueLocation::new(trail, value);
                record_unique_value(
                    &mut seen_items,
                    value_to_string(value),
                    location,
                    ctx,
                    state,
                );
            });
    }
}

/// Keep the first occurrence and report each duplicate at both original locations.
fn record_unique_value<Key: Eq + Hash>(
    seen_items: &mut HashMap<Key, ValueLocation>,
    key: Key,
    location: ValueLocation,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    match seen_items.entry(key) {
        Entry::Occupied(first) => {
            ctx.add_duplicate_value_violation_pair(state, first.get(), &location);
        }
        Entry::Vacant(entry) => {
            entry.insert(location);
        }
    }
}

/// Convert a `ValidatableValue` to a string for comparison purposes.
fn value_to_string<V: ValidatableValue>(value: &V) -> String {
    if let Some(string) = value.as_str() {
        return string.into_owned();
    }
    if value.is_null() {
        return "__NULL__".to_owned();
    }
    // For complex types, we can't easily compare
    "__COMPLEX__".to_owned()
}

#[cfg(test)]
mod tests {
    use avdschema::any::SourceSchema;
    use avdschema::dict::SourceDict;
    use avdschema::list::SourceList;
    use avdschema::str::SourceStr;
    use ordermap::OrderMap;
    use serde_json::Value;

    use super::*;
    use crate::Configuration;
    use crate::feedback::CoercionNote;
    use crate::feedback::Feedback;
    use crate::validation::test_utils::TestValidate as _;

    #[test]
    fn validate_type_ok() {
        let schema = SourceList::default();
        let input = serde_json::json!(["foo", "bar"]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert!(ctx.result.errors.is_empty() && ctx.result.infos.is_empty());
    }

    #[test]
    fn validate_type_err() {
        let schema = SourceList::default();
        let input: Value = true.into();
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec![].into(),
                span: None,
                issue: Violation::InvalidType {
                    expected: Type::List,
                    found: Type::Bool
                }
                .into()
            }]
        );
    }

    #[test]
    fn validate_item_type_ok() {
        let schema = SourceList {
            items: Some(SourceSchema::Str(SourceStr::default()).into()),
            ..Default::default()
        };
        let input = serde_json::json!(["foo", "bar"]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert!(ctx.result.errors.is_empty() && ctx.result.infos.is_empty());
    }

    #[test]
    fn validate_item_type_err() {
        let schema = SourceList {
            items: Some(Box::new(SourceStr::default().into())),
            ..Default::default()
        };
        let input = serde_json::json!([{}, {}]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["0".into()].into(),
                    span: None,
                    issue: Violation::InvalidType {
                        expected: Type::Str,
                        found: Type::Dict
                    }
                    .into()
                },
                Feedback {
                    source: None,
                    path: vec!["1".into()].into(),
                    span: None,
                    issue: Violation::InvalidType {
                        expected: Type::Str,
                        found: Type::Dict
                    }
                    .into()
                }
            ]
        );
    }

    #[test]
    fn validate_item_type_coercion_ok_err() {
        let schema = SourceList {
            items: Some(Box::new(SourceStr::default().into())),
            ..Default::default()
        };
        let input = serde_json::json!([1, []]);
        let configuration = Configuration {
            return_coercion_infos: true,
            return_coerced_data: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let coerced = schema.validate(&input, &mut ctx);
        // Int 1 is coerced to String "1"
        assert_eq!(
            ctx.result.infos,
            vec![Feedback {
                source: None,
                path: vec!["0".into()].into(),
                span: None,
                issue: CoercionNote {
                    found: 1.into(),
                    made: "1".into()
                }
                .into()
            }]
        );
        // Second item [] is invalid (SourceList, not SourceStr)
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["1".into()].into(),
                span: None,
                issue: Violation::InvalidType {
                    expected: Type::Str,
                    found: Type::List
                }
                .into()
            },]
        );
        // Coerced output should have "1" for first item, original [] preserved for invalid second item
        assert_eq!(coerced, Some(serde_json::json!(["1", []])));
    }

    #[test]
    fn validate_min_length_ok() {
        let schema = SourceList {
            min_length: Some(1),
            ..Default::default()
        };
        let input = serde_json::json!(["foo", "bar"]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert!(ctx.result.errors.is_empty() && ctx.result.infos.is_empty());
    }

    #[test]
    fn validate_min_length_err() {
        let schema = SourceList {
            min_length: Some(3),
            ..Default::default()
        };
        let input = serde_json::json!(["foo", "bar"]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec![].into(),
                span: None,
                issue: Violation::LengthBelowMinimum {
                    minimum: 3,
                    found: 2
                }
                .into()
            }]
        );
    }

    #[test]
    fn validate_max_length_ok() {
        let schema = SourceList {
            max_length: Some(2),
            ..Default::default()
        };
        let input = serde_json::json!(["foo", "bar"]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert!(ctx.result.errors.is_empty() && ctx.result.infos.is_empty());
    }

    #[test]
    fn validate_max_length_err() {
        let schema = SourceList {
            max_length: Some(2),
            ..Default::default()
        };
        let input = serde_json::json!(["foo", "bar", "baz"]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec![].into(),
                span: None,
                issue: Violation::LengthAboveMaximum {
                    maximum: 2,
                    found: 3
                }
                .into()
            }]
        );
    }

    #[test]
    fn validate_primary_key_ok() {
        let schema = SourceList {
            items: Some(Box::new(
                SourceDict {
                    keys: Some(OrderMap::from_iter([(
                        "foo".parse().unwrap(),
                        SourceStr::default().into(),
                    )])),
                    ..Default::default()
                }
                .into(),
            )),
            primary_key: Some("foo".into()),
            ..Default::default()
        };
        let input = serde_json::json!([{ "foo": "v1" }, { "foo": "v2" }]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert!(ctx.result.errors.is_empty() && ctx.result.infos.is_empty());
    }

    #[test]
    fn validate_primary_key_required_err() {
        let schema = SourceList {
            items: Some(Box::new(
                SourceDict {
                    keys: Some(OrderMap::from_iter([(
                        "foo".parse().unwrap(),
                        SourceStr::default().into(),
                    )])),
                    ..Default::default()
                }
                .into(),
            )),
            primary_key: Some("foo".into()),
            ..Default::default()
        };
        let input = serde_json::json!([{ "foo": null }, { "foo": "v1" }]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["0".into()].into(),
                span: None,
                issue: Violation::MissingRequiredKey { key: "foo".into() }.into()
            }]
        );
    }

    #[test]
    fn validate_primary_key_not_unique_err() {
        let schema = SourceList {
            items: Some(Box::new(
                SourceDict {
                    keys: Some(OrderMap::from_iter([(
                        "foo".parse().unwrap(),
                        SourceStr::default().into(),
                    )])),
                    ..Default::default()
                }
                .into(),
            )),
            primary_key: Some("foo".into()),
            ..Default::default()
        };
        let input = serde_json::json!([{ "foo": "111" }, { "foo": "222" }, { "foo": "111" }]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["0".into(), "foo".into()].into(),
                    span: None,
                    issue: Violation::ValueNotUnique {
                        other_path: vec!["2".into(), "foo".into()].into(),
                        other_span: None,
                        other_source: None,
                    }
                    .into()
                },
                Feedback {
                    source: None,
                    path: vec!["2".into(), "foo".into()].into(),
                    span: None,
                    issue: Violation::ValueNotUnique {
                        other_path: vec!["0".into(), "foo".into()].into(),
                        other_span: None,
                        other_source: None,
                    }
                    .into()
                }
            ]
        );
    }

    #[test]
    fn validate_allow_duplicate_primary_key_ok() {
        let schema = SourceList {
            items: Some(Box::new(
                SourceDict {
                    keys: Some(OrderMap::from_iter([(
                        "foo".parse().unwrap(),
                        SourceStr::default().into(),
                    )])),
                    ..Default::default()
                }
                .into(),
            )),
            primary_key: Some("foo".into()),
            allow_duplicate_primary_key: Some(true),
            ..Default::default()
        };
        let input = serde_json::json!([{ "foo": "111" }, { "foo": "222" }, { "foo": "111" }]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(ctx.result.errors.as_slice(), []);
    }

    #[test]
    fn validate_unique_keys_through_nested_list_err() {
        let schema = SourceList {
            items: Some(Box::new(
                SourceDict {
                    keys: Some(OrderMap::from_iter([(
                        "aliases".parse().unwrap(),
                        SourceList {
                            items: Some(Box::new(
                                SourceDict {
                                    keys: Some(OrderMap::from_iter([(
                                        "name".parse().unwrap(),
                                        SourceStr::default().into(),
                                    )])),
                                    ..Default::default()
                                }
                                .into(),
                            )),
                            ..Default::default()
                        }
                        .into(),
                    )])),
                    ..Default::default()
                }
                .into(),
            )),
            unique_keys: Some(vec!["aliases.name".into()]),
            ..Default::default()
        };
        let input = serde_json::json!([
            {"aliases": [{"name": "dup"}]},
            {"aliases": [{"name": "dup"}]}
        ]);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);

        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["0".into(), "aliases".into(), "0".into(), "name".into()].into(),
                    span: None,
                    issue: Violation::ValueNotUnique {
                        other_path: vec!["1".into(), "aliases".into(), "0".into(), "name".into()]
                            .into(),
                        other_span: None,
                        other_source: None,
                    }
                    .into()
                },
                Feedback {
                    source: None,
                    path: vec!["1".into(), "aliases".into(), "0".into(), "name".into()].into(),
                    span: None,
                    issue: Violation::ValueNotUnique {
                        other_path: vec!["0".into(), "aliases".into(), "0".into(), "name".into()]
                            .into(),
                        other_span: None,
                        other_source: None,
                    }
                    .into()
                }
            ]
        );
    }
}
