// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::borrow::Borrow as _;
use std::borrow::Cow;

use avdschema::DeprecationView;
use avdschema::DictView;
use avdschema::SchemaView;

use super::NodeValidation;
use super::invalid_type;
use crate::context::Context;
use crate::context::ValidationState;
use crate::feedback::Deprecated;
use crate::feedback::Removed;
use crate::feedback::Type;
use crate::feedback::Violation;
use crate::validatable::ValidatableMapping;
use crate::validatable::ValidatableValue;

/// Validate the mapping node before recursively validating its values.
///
/// Required keys are checked by [`finish_node_validation`] to preserve the
/// existing diagnostic order around eager child traversal.
///
/// Returns [`NodeValidation::Valid`] with a mapping view when traversal may
/// continue, [`NodeValidation::Null`] for an accepted null, or
/// [`NodeValidation::Invalid`] after recording an invalid-type diagnostic.
pub(crate) fn validate_node<'a, V: ValidatableValue>(
    schema: DictView<'_>,
    value: &'a V,
    ctx: &mut Context,
    state: &mut ValidationState,
) -> NodeValidation<V::Mapping<'a>> {
    if let Some(mapping) = value.as_mapping() {
        validate_duplicate_keys(&mapping, ctx, state);
        NodeValidation::Valid(mapping)
    } else {
        invalid_type(value, schema.common().required(), ctx, state, Type::Dict)
    }
}

/// Complete mapping-node validation after recursive child validation.
pub(crate) fn finish_node_validation<'a, M: ValidatableMapping<'a>>(
    schema: DictView<'_>,
    value: &M::Value,
    input: &M,
    ctx: &mut Context,
    state: &ValidationState,
) {
    validate_required_keys(schema, value, input, ctx, state);
}

fn validate_duplicate_keys<'a, M: ValidatableMapping<'a>>(
    input: &M,
    ctx: &mut Context,
    state: &mut ValidationState,
) {
    for duplicate_key in input.duplicate_keys() {
        state.path.push(duplicate_key.key.to_owned());
        for (source, span) in duplicate_key.locations {
            ctx.add_error_with_span(state, span, source, Violation::DuplicateKey());
        }
        state.path.pop();
    }
}

fn validate_required_keys<'a, M: ValidatableMapping<'a>>(
    schema: DictView<'_>,
    value: &M::Value,
    input: &M,
    ctx: &mut Context,
    state: &ValidationState,
) {
    // Don't validate required keys if we are below a dict with relaxed validation or if we are at the root level.
    if state.relaxed_validation
        || (ctx.configuration.ignore_required_keys_on_root_dict && state.path.is_empty())
    {
        return;
    }
    for (key, key_schema) in schema.keys() {
        if key_schema.required() && !input.contains_key(key) {
            ctx.add_error_for(
                state,
                value,
                Violation::MissingRequiredKey {
                    key: key.to_owned(),
                },
            );
        }
    }
}

/// Check for deprecation settings in the given schema and return a bool if there was an error that should stop further validation.
pub(crate) fn check_deprecation<'a, M: ValidatableMapping<'a>>(
    key_schema: SchemaView<'_>,
    key_span: Option<crate::feedback::SourceSpan>,
    key_source: Option<&str>,
    parent_dict_input: &M,
    ctx: &mut Context,
    state: &ValidationState,
    key_prefix: &str,
) -> bool {
    if let Some(deprecation) = key_schema.deprecation() {
        if deprecation.removed() {
            // Preserve the existing warning gate for removed keys.
            if !deprecation.warning() {
                return false;
            }
            ctx.add_error_with_span(
                state,
                key_span,
                key_source,
                Violation::Removed(removed_from_view(&state.path, deprecation, key_prefix)),
            );
            true
        } else {
            if deprecation.warning() {
                ctx.add_warning_with_span(
                    state,
                    key_span.clone(),
                    key_source,
                    deprecated_from_view(&state.path, deprecation, key_prefix),
                );
            }
            if !state.relaxed_validation
                && !deprecation.allow_with_new_key()
                && let Some(schema_new_key) = deprecation.new_key()
            {
                // Split the new_key on ' or ' in case of multiple new keys.
                // Then check if any of the new keys are set in the inputs at the same time as the deprecated key,
                // adding conflict errors if found
                schema_new_key.split(" or ").for_each(|new_key| {
                    let mut path_parts = new_key.split('.');
                    if let Some(root_key) = path_parts.next()
                        && let Some(root_value) =
                            parent_dict_input.get(&format!("{key_prefix}{root_key}"))
                    {
                        // Check if the rest of the path exists
                        let rest_of_path: Vec<_> = path_parts.collect();
                        let exists = if rest_of_path.is_empty() {
                            true
                        } else {
                            root_value.borrow().path_exists(&rest_of_path.join("."))
                        };
                        if exists {
                            ctx.add_error_with_span(
                                state,
                                key_span.clone(),
                                key_source,
                                Violation::DeprecatedConflict {
                                    other_path: std::iter::once(format!("{key_prefix}{root_key}"))
                                        .chain(rest_of_path.iter().map(|part| (*part).to_owned()))
                                        .collect::<Vec<_>>()
                                        .into(),
                                    url: deprecation.url().map(ToOwned::to_owned).into(),
                                },
                            );
                        }
                    }
                });
            }
            // Even with a conflict error we still want to validate everything else.
            false
        }
    } else {
        false
    }
}

fn deprecated_from_view(
    path: &crate::feedback::Path,
    deprecation: DeprecationView<'_>,
    key_prefix: &str,
) -> Deprecated {
    Deprecated::from_parts(
        path,
        replacement(deprecation, key_prefix).as_deref(),
        deprecation.remove_in_version(),
        deprecation.url(),
    )
}

fn removed_from_view(
    path: &crate::feedback::Path,
    deprecation: DeprecationView<'_>,
    key_prefix: &str,
) -> Removed {
    Removed::from_parts(
        path,
        replacement(deprecation, key_prefix).as_deref(),
        deprecation.remove_in_version(),
        deprecation.url(),
        deprecation.upgrade_handler(),
    )
}

fn replacement<'a>(deprecation: DeprecationView<'a>, prefix: &str) -> Option<Cow<'a, str>> {
    deprecation.new_key().map(|key| {
        if prefix.is_empty() {
            Cow::Borrowed(key)
        } else {
            Cow::Owned(
                key.split(" or ")
                    .map(|key| format!("{prefix}{key}"))
                    .collect::<Vec<_>>()
                    .join(" or "),
            )
        }
    })
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use avdschema::DynamicKeySource;
    use avdschema::any::SourceSchema;
    use avdschema::base::Base;
    use avdschema::base::Deprecation;
    use avdschema::dict::DynamicKeyOverrides;
    use avdschema::dict::SourceDict;
    use avdschema::dict::SourceRootDict;
    use avdschema::int::SourceInt;
    use avdschema::list::SourceList;
    use avdschema::str::SourceStr;
    use ordermap::OrderMap;
    use serde::Deserialize as _;
    use yaml_parser::parse;

    use super::*;
    use crate::context::Configuration;
    use crate::context::Context;
    use crate::feedback::CoercionNote;
    use crate::feedback::Feedback;
    use crate::feedback::SourceSpan;
    use crate::feedback::WarningIssue;
    use crate::validation::store::StoreValidate as _;
    use crate::validation::test_utils::TestValidate as _;
    use crate::validation::test_utils::get_test_store;

    #[test]
    fn validate_type_ok() {
        let schema = SourceDict::default();
        let input = serde_json::json!({ "foo": true });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert!(ctx.result.errors.is_empty() && ctx.result.infos.is_empty());
    }

    #[test]
    fn validate_type_err() {
        let schema = SourceDict::default();
        let input = serde_json::json!(true);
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
                    expected: Type::Dict,
                    found: Type::Bool
                }
                .into()
            }]
        );
    }

    #[test]
    fn validate_key_type_ok() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([
                ("foo".parse().unwrap(), SourceStr::default().into()),
                ("bar".parse().unwrap(), SourceInt::default().into()),
            ])),
            ..Default::default()
        };
        let input = serde_json::json!({ "foo": "bar", "bar": 123 });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert!(ctx.result.errors.is_empty() && ctx.result.infos.is_empty());
    }

    #[test]
    fn validate_key_type_err() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([
                ("foo".parse().unwrap(), SourceStr::default().into()),
                ("bar".parse().unwrap(), SourceInt::default().into()),
            ])),
            ..Default::default()
        };
        let input = serde_json::json!({ "foo": [], "bar": "boo" });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: None,
                    issue: Violation::InvalidType {
                        expected: Type::Str,
                        found: Type::List
                    }
                    .into()
                },
                Feedback {
                    source: None,
                    path: vec!["bar".into()].into(),
                    span: None,
                    issue: Violation::InvalidType {
                        expected: Type::Int,
                        found: Type::Str
                    }
                    .into()
                }
            ]
        );
    }

    #[test]
    fn validate_key_type_coerced_ok() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([
                ("foo".parse().unwrap(), SourceStr::default().into()),
                ("bar".parse().unwrap(), SourceInt::default().into()),
            ])),
            ..Default::default()
        };
        let input = serde_json::json!({ "foo": 321, "bar": "123" });
        let configuration = Configuration {
            return_coercion_infos: true,
            return_coerced_data: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let coerced = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(
            ctx.result.infos,
            vec![
                Feedback {
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: None,
                    issue: CoercionNote {
                        found: 321.into(),
                        made: "321".into()
                    }
                    .into()
                },
                Feedback {
                    source: None,
                    path: vec!["bar".into()].into(),
                    span: None,
                    issue: CoercionNote {
                        found: "123".into(),
                        made: 123.into()
                    }
                    .into()
                }
            ]
        );
        assert_eq!(
            coerced,
            Some(serde_json::json!({ "foo": "321", "bar": 123 }))
        );
    }

    #[test]
    fn any_schema_validation_returns_referenced_coercion_result() {
        let schema = SourceSchema::Dict(SourceDict {
            base: Base {
                schema_ref: Some("eos_config#".parse().unwrap()),
                ..Default::default()
            },
            ..Default::default()
        });
        let input = serde_json::json!({ "key1": 123 });
        let configuration = Configuration {
            return_coercion_infos: true,
            return_coerced_data: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let coerced = schema.validate(&input, &mut ctx);

        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(
            ctx.result.infos,
            vec![Feedback {
                source: None,
                path: vec!["key1".into()].into(),
                span: None,
                issue: CoercionNote {
                    found: 123.into(),
                    made: "123".into(),
                }
                .into(),
            }]
        );
        assert_eq!(coerced, Some(serde_json::json!({ "key1": "123" })));
    }

    #[test]
    fn validate_dynamic_keys_ok() {
        let schema = SourceRootDict {
            keys: Some(OrderMap::from_iter([(
                "node_type_keys".parse().unwrap(),
                SourceList {
                    items: Some(Box::new(
                        SourceDict {
                            keys: Some(OrderMap::from_iter([(
                                "key".parse().unwrap(),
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
            dynamic_keys: Some(OrderMap::from_iter([(
                DynamicKeySource::NodeTypes,
                SourceInt {
                    max: Some(10),
                    ..Default::default()
                }
                .into(),
            )])),
            allow_other_keys: Some(true),
            ..Default::default()
        };
        let input = serde_json::json!(
            { "node_type_keys": [{"key": "dynkey1"}, {"key": "dynkey2"}], "dynkey1": 5, "dynkey2": 9 });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.errors, vec![]);
        assert_eq!(ctx.result.infos, vec![]);
    }

    #[test]
    fn validate_dynamic_keys_err() {
        let schema = SourceRootDict {
            keys: Some(OrderMap::from_iter([(
                "node_type_keys".parse().unwrap(),
                SourceList {
                    items: Some(Box::new(
                        SourceDict {
                            keys: Some(OrderMap::from_iter([(
                                "key".parse().unwrap(),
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
            dynamic_keys: Some(OrderMap::from_iter([(
                DynamicKeySource::NodeTypes,
                SourceInt {
                    max: Some(10),
                    ..Default::default()
                }
                .into(),
            )])),
            allow_other_keys: Some(true),
            ..Default::default()
        };
        let input = serde_json::json!(
            { "node_type_keys": [{"key": "dynkey1"}, {"key": "dynkey2"}], "dynkey1": 11, "dynkey2": "wrong" });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos, vec![]);
        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["dynkey1".into()].into(),
                    span: None,
                    issue: Violation::ValueAboveMaximum {
                        maximum: 10,
                        found: 11
                    }
                    .into()
                },
                Feedback {
                    source: None,
                    path: vec!["dynkey2".into()].into(),
                    span: None,
                    issue: Violation::InvalidType {
                        expected: Type::Int,
                        found: Type::Str
                    }
                    .into()
                }
            ]
        );
    }

    #[test]
    fn validate_dynamic_keys_from_overrides_ok() {
        let schema = SourceRootDict {
            dynamic_keys: Some(OrderMap::from_iter([(
                DynamicKeySource::NodeTypes,
                SourceInt {
                    max: Some(10),
                    ..Default::default()
                }
                .into(),
            )])),
            allow_other_keys: Some(true),
            keys: Some(OrderMap::default()),
            ..Default::default()
        };
        let input = serde_json::json!({ "dynkey1": 5 });
        let configuration = Configuration {
            dynamic_key_overrides: Some(Arc::new(DynamicKeyOverrides::from_iter([(
                "dynkey1".into(),
                "node_type_keys.key".into(),
            )]))),
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(ctx.result.infos.as_slice(), []);
    }

    #[test]
    fn validate_static_key_beats_dynamic_key_override_collision() {
        let schema = SourceRootDict {
            keys: Some(OrderMap::from_iter([(
                "dynkey1".parse().unwrap(),
                SourceStr::default().into(),
            )])),
            dynamic_keys: Some(OrderMap::from_iter([(
                DynamicKeySource::NodeTypes,
                SourceInt {
                    max: Some(10),
                    ..Default::default()
                }
                .into(),
            )])),
            allow_other_keys: Some(true),
            ..Default::default()
        };
        let input = serde_json::json!({ "dynkey1": "static schema value" });
        let configuration = Configuration {
            dynamic_key_overrides: Some(Arc::new(DynamicKeyOverrides::from_iter([(
                "dynkey1".into(),
                "node_type_keys.key".into(),
            )]))),
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(ctx.result.infos.as_slice(), []);
    }

    #[test]
    fn validate_dynamic_keys_from_defaults_ok() {
        let schema = SourceRootDict {
            keys: Some(OrderMap::from_iter([(
                "node_type_keys".parse().unwrap(),
                SourceList {
                    items: Some(Box::new(
                        SourceDict {
                            keys: Some(OrderMap::from_iter([(
                                "key".parse().unwrap(),
                                SourceStr::default().into(),
                            )])),
                            ..Default::default()
                        }
                        .into(),
                    )),
                    base: Base {
                        default: Some(vec![
                            serde_json::json!({"key": "dynkey1"}),
                            serde_json::json!({"key": "dynkey2"}),
                        ]),
                        ..Default::default()
                    },
                    ..Default::default()
                }
                .into(),
            )])),
            dynamic_keys: Some(OrderMap::from_iter([(
                DynamicKeySource::NodeTypes,
                SourceInt {
                    max: Some(10),
                    ..Default::default()
                }
                .into(),
            )])),
            allow_other_keys: Some(true),
            ..Default::default()
        };
        let input = serde_json::json!({ "dynkey1": 5, "dynkey2": 9 });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(ctx.result.infos.as_slice(), []);
    }

    #[test]
    fn validate_dynamic_keys_from_defaults_err() {
        let schema = SourceRootDict {
            keys: Some(OrderMap::from_iter([(
                "node_type_keys".parse().unwrap(),
                SourceList {
                    items: Some(Box::new(
                        SourceDict {
                            keys: Some(OrderMap::from_iter([(
                                "key".parse().unwrap(),
                                SourceStr::default().into(),
                            )])),
                            ..Default::default()
                        }
                        .into(),
                    )),
                    base: Base {
                        default: Some(vec![
                            serde_json::json!({"key": "dynkey1"}),
                            serde_json::json!({"key": "dynkey2"}),
                        ]),
                        ..Default::default()
                    },
                    ..Default::default()
                }
                .into(),
            )])),
            dynamic_keys: Some(OrderMap::from_iter([(
                DynamicKeySource::NodeTypes,
                SourceDict {
                    keys: Some(OrderMap::from_iter([(
                        "sub_key".parse().unwrap(),
                        SourceInt {
                            max: Some(10),
                            ..Default::default()
                        }
                        .into(),
                    )])),
                    ..Default::default()
                }
                .into(),
            )])),
            allow_other_keys: Some(true),
            ..Default::default()
        };
        let input =
            serde_json::json!({ "dynkey1": {"sub_key": 11, "bad_key": true}, "dynkey2": "wrong" });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["dynkey1".into(), "sub_key".into()].into(),
                    span: None,
                    issue: Violation::ValueAboveMaximum {
                        maximum: 10,
                        found: 11
                    }
                    .into()
                },
                Feedback {
                    source: None,
                    path: vec!["dynkey1".into(), "bad_key".into()].into(),
                    span: None,
                    issue: Violation::UnexpectedKey {}.into()
                },
                Feedback {
                    source: None,
                    path: vec!["dynkey2".into()].into(),
                    span: None,
                    issue: Violation::InvalidType {
                        expected: Type::Dict,
                        found: Type::Str
                    }
                    .into()
                }
            ]
        );
    }

    #[test]
    fn validate_key_allowed_ok() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr::default().into(),
            )])),
            allow_other_keys: Some(true),
            ..Default::default()
        };
        let input = serde_json::json!({ "foo": "ok", "foo1": "wrong" });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert!(ctx.result.errors.is_empty() && ctx.result.infos.is_empty());
    }

    #[test]
    fn validate_key_allowed_err() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr::default().into(),
            )])),
            ..Default::default()
        };
        let input = serde_json::json!({ "foo": "ok", "foo1": "wrong" });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["foo1".into()].into(),
                span: None,
                issue: Violation::UnexpectedKey().into()
            }]
        );
    }

    #[test]
    fn validate_yaml_unexpected_key_uses_key_span() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr::default().into(),
            )])),
            ..Default::default()
        };
        let (docs, errors) = parse("bar: 1\n");
        assert_eq!(errors.as_slice(), []);
        let input = docs.first().expect("expected a parsed document");

        let mut ctx = Context::new(None);
        let _ = schema.validate(input, &mut ctx);

        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["bar".into()].into(),
                span: Some(SourceSpan { start: 0, end: 3 }),
                issue: Violation::UnexpectedKey().into()
            }]
        );
    }

    #[test]
    fn validate_yaml_duplicate_key_err() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr::default().into(),
            )])),
            ..Default::default()
        };
        let (docs, errors) = parse("foo: one\nfoo: two\n");
        assert_eq!(errors.as_slice(), []);
        let input = docs.first().expect("expected a parsed document");

        let mut ctx = Context::new(None);
        let _ = schema.validate(input, &mut ctx);

        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: Some(SourceSpan { start: 0, end: 3 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: Some(SourceSpan { start: 9, end: 12 }),
                    issue: Violation::DuplicateKey().into()
                }
            ]
        );
    }

    #[test]
    fn validate_yaml_duplicate_key_err_on_schema_validated_nested_dict() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "outer".parse().unwrap(),
                SourceDict {
                    keys: Some(OrderMap::from_iter([(
                        "inner".parse().unwrap(),
                        SourceStr::default().into(),
                    )])),
                    ..Default::default()
                }
                .into(),
            )])),
            ..Default::default()
        };
        let (docs, errors) = parse("outer:\n  inner: one\n  inner: two\n");
        assert_eq!(errors.as_slice(), []);
        let input = docs.first().expect("expected a parsed document");

        let mut ctx = Context::new(None);
        let _ = schema.validate(input, &mut ctx);

        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["outer".into(), "inner".into()].into(),
                    span: Some(SourceSpan { start: 9, end: 14 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    source: None,
                    path: vec!["outer".into(), "inner".into()].into(),
                    span: Some(SourceSpan { start: 22, end: 27 }),
                    issue: Violation::DuplicateKey().into()
                }
            ]
        );
    }

    #[test]
    fn validate_yaml_duplicate_key_restores_path_before_later_errors() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([
                ("foo".parse().unwrap(), SourceStr::default().into()),
                ("baz".parse().unwrap(), SourceStr::default().into()),
            ])),
            ..Default::default()
        };
        let (docs, errors) = parse("foo: one\nfoo: two\nbaz: one\nbaz: two\nbar: one\n");
        assert_eq!(errors.as_slice(), []);
        let input = docs.first().expect("expected a parsed document");

        let mut ctx = Context::new(None);
        let _ = schema.validate(input, &mut ctx);

        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: Some(SourceSpan { start: 0, end: 3 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: Some(SourceSpan { start: 9, end: 12 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    source: None,
                    path: vec!["baz".into()].into(),
                    span: Some(SourceSpan { start: 18, end: 21 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    source: None,
                    path: vec!["baz".into()].into(),
                    span: Some(SourceSpan { start: 27, end: 30 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    source: None,
                    path: vec!["bar".into()].into(),
                    span: Some(SourceSpan { start: 36, end: 39 }),
                    issue: Violation::UnexpectedKey().into()
                },
            ]
        );
    }

    #[test]
    fn validate_yaml_non_string_key_does_not_match_schema_key() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "123".parse().unwrap(),
                SourceStr::default().into(),
            )])),
            ..Default::default()
        };
        let (docs, errors) = parse("123: value\n");
        assert_eq!(errors.as_slice(), []);
        let input = docs.first().expect("expected a parsed document");

        let mut ctx = Context::new(None);
        let _ = schema.validate(input, &mut ctx);

        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["123".into()].into(),
                span: Some(SourceSpan { start: 0, end: 3 }),
                issue: Violation::UnexpectedKey().into()
            }]
        );
    }

    #[test]
    fn validate_yaml_non_string_key_allowed_and_preserved_in_coerced_output() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr::default().into(),
            )])),
            allow_other_keys: Some(true),
            ..Default::default()
        };
        let (docs, errors) = parse("123: value\n");
        assert_eq!(errors.as_slice(), []);
        let input = docs.first().expect("expected a parsed document");

        let configuration = Configuration {
            return_coerced_data: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let coerced = schema
            .validate(input, &mut ctx)
            .expect("expected coerced data");

        assert_eq!(ctx.result.errors.as_slice(), []);
        let yaml_parser::Value::Mapping(pairs) = coerced.value else {
            panic!("expected coerced mapping");
        };
        let pair = pairs.first().expect("expected one mapping pair");
        assert!(matches!(
            pair.key.value,
            yaml_parser::Value::Int(yaml_parser::Integer::I64(123))
        ));
        assert_eq!(pair.key.span, yaml_parser::Span::new(0..3));
        assert_eq!(pair.pair_span, yaml_parser::Span::new(0..10));
    }

    /// Test that keys starting with underscore are preserved in output but not validated
    #[test]
    fn validate_underscore_key_preserved() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr::default().into(),
            )])),
            ..Default::default()
        };
        // _internal key should be preserved but not validated
        let input = serde_json::json!({ "foo": "ok", "_internal": {"nested": "data"} });
        let configuration = Configuration {
            return_coerced_data: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let coerced = schema.validate(&input, &mut ctx);
        // No errors - _internal is ignored, foo is valid
        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(ctx.result.infos.as_slice(), []);
        // Coerced output should include _internal key unchanged
        assert_eq!(
            coerced,
            Some(serde_json::json!({ "foo": "ok", "_internal": {"nested": "data"} }))
        );
    }

    // Tests a key that is marked as deprecated returns the proper warning.
    // Also verifies that regular validation is still done on the field even if it is deprecated.
    // Uses min_length to verify validation continues (lenient validation coerces int 123 to "123")
    #[test]
    fn validate_key_deprecated_ok() {
        let schema: SourceDict = SourceDict::deserialize(serde_json::json!({
            "keys": {
                "foo": {
                    "type": "str",
                    "min_length": 5,
                    "deprecation": {
                        "warning": true,
                        "remove_in_version": "1.2.3",
                    }
                }
            }
        }))
        .unwrap();
        // Input is int 123, which coerces to "123" (3 chars) - violates min_length: 5
        let input = serde_json::json!({"foo": 123});
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.warnings,
            vec![Feedback {
                source: None,
                path: vec!["foo".into()].into(),
                span: None,
                issue: WarningIssue::Deprecated(Deprecated {
                    path: vec!["foo".into()].into(),
                    replacement: None.into(),
                    version: Some("1.2.3".into()).into(),
                    url: None.into()
                })
            }]
        );
        // SourceInt 123 coerces to string "123"
        // The min_length: 5 constraint is violated (3 < 5)
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["foo".into()].into(),
                span: None,
                issue: Violation::LengthBelowMinimum {
                    minimum: 5,
                    found: 3
                }
                .into()
            }]
        );
    }

    #[test]
    fn validate_yaml_deprecated_key_uses_key_span() {
        let schema: SourceDict = SourceDict::deserialize(serde_json::json!({
            "keys": {
                "foo": {
                    "type": "str",
                    "deprecation": {
                        "warning": true,
                        "remove_in_version": "1.2.3",
                    }
                }
            }
        }))
        .unwrap();
        let (docs, errors) = parse("foo: bar\n");
        assert_eq!(errors.as_slice(), []);
        let input = docs.first().expect("expected a parsed document");

        let mut ctx = Context::new(None);
        let _ = schema.validate(input, &mut ctx);

        assert_eq!(
            ctx.result.warnings,
            vec![Feedback {
                source: None,
                path: vec!["foo".into()].into(),
                span: Some(SourceSpan { start: 0, end: 3 }),
                issue: WarningIssue::Deprecated(Deprecated {
                    path: vec!["foo".into()].into(),
                    replacement: None.into(),
                    version: Some("1.2.3".into()).into(),
                    url: None.into()
                })
            }]
        );
    }

    // Tests a key that is marked as removed returns the proper error.
    // Also verifies that no other validation is done on the field,
    // notice the type is wrong in our input but no type error is returned.
    #[test]
    fn validate_key_removed_err() {
        let schema: SourceDict = SourceDict::deserialize(serde_json::json!({
            "keys": {
                "foo": {
                    "type": "str",
                    "deprecation": {
                        "warning": true,
                        "removed": true
                    }
                }
            }
        }))
        .unwrap();
        let input = serde_json::json!({"foo": 123});
        let configuration = Configuration {
            return_coerced_data: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let coerced = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(coerced, Some(input));
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["foo".into()].into(),
                span: None,
                issue: Violation::Removed(Removed {
                    path: vec!["foo".into()].into(),
                    replacement: None.into(),
                    version: None.into(),
                    url: None.into(),
                    upgrade_handler: None,
                })
                .into()
            }]
        );
    }

    // Tests a key that is marked as deprecated but where warning is disabled
    // does not return any warning.
    #[test]
    fn validate_key_deprecated_no_warning_ok() {
        let schema: SourceDict = SourceDict::deserialize(serde_json::json!({
            "keys": {
                "foo": {
                    "type": "str",
                    "deprecation": {
                        "warning": false,
                        "remove_in_version": "1.2.3",
                    }
                }
            }
        }))
        .unwrap();
        let input = serde_json::json!({"foo": "blah"});
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(ctx.result.warnings.as_slice(), []);
        assert_eq!(ctx.result.errors.as_slice(), []);
    }

    fn deprecated_no_warning_schema(new_key: &str, allow_with_new_key: Option<bool>) -> SourceDict {
        SourceDict {
            keys: Some(OrderMap::from_iter([
                (
                    "old_key".parse().unwrap(),
                    SourceStr {
                        base: Base {
                            deprecation: Some(Deprecation {
                                warning: false,
                                new_key: Some(new_key.into()),
                                allow_with_new_key,
                                url: Some("https://example.com/migration".into()),
                                ..Default::default()
                            }),
                            ..Default::default()
                        },
                        min_length: Some(5),
                        ..Default::default()
                    }
                    .into(),
                ),
                ("new_key".parse().unwrap(), SourceStr::default().into()),
                (
                    "methods".parse().unwrap(),
                    SourceList {
                        items: Some(Box::new(
                            SourceDict {
                                keys: Some(OrderMap::from_iter([(
                                    "group".parse().unwrap(),
                                    SourceStr::default().into(),
                                )])),
                                ..Default::default()
                            }
                            .into(),
                        )),
                        ..Default::default()
                    }
                    .into(),
                ),
            ])),
            ..Default::default()
        }
    }

    #[test]
    fn validate_key_deprecated_no_warning_conflicts() {
        for allow_with_new_key in [None, Some(false), Some(true)] {
            for (new_key, input, conflicts) in [
                (
                    "new_key",
                    serde_json::json!({"old_key": "old_value", "new_key": "new_value"}),
                    vec!["new_key"],
                ),
                (
                    "new_key",
                    serde_json::json!({"old_key": "old_value"}),
                    vec![],
                ),
                (
                    "new_key",
                    serde_json::json!({"new_key": "new_value"}),
                    vec![],
                ),
                (
                    "methods.group",
                    serde_json::json!({"old_key": "old_value", "methods": [{"group": "new_value"}]}),
                    vec!["methods.group"],
                ),
                (
                    "methods.group",
                    serde_json::json!({"old_key": "old_value", "methods": [{}]}),
                    vec![],
                ),
                (
                    "new_key or methods.group",
                    serde_json::json!({
                        "old_key": "old_value",
                        "new_key": "new_value",
                        "methods": [{"group": "new_value"}]
                    }),
                    vec!["new_key", "methods.group"],
                ),
            ] {
                let schema = deprecated_no_warning_schema(new_key, allow_with_new_key);
                let mut ctx = Context::new(None);
                let _ = schema.validate(&input, &mut ctx);

                let expected_errors: Vec<_> = conflicts
                    .into_iter()
                    .filter(|_| allow_with_new_key != Some(true))
                    .map(|other_path| Feedback {
                        source: None,
                        path: vec!["old_key".into()].into(),
                        span: None,
                        issue: Violation::DeprecatedConflict {
                            other_path: other_path.into(),
                            url: Some("https://example.com/migration".into()).into(),
                        }
                        .into(),
                    })
                    .collect();
                assert_eq!(ctx.result.infos.as_slice(), []);
                assert_eq!(ctx.result.warnings.as_slice(), []);
                assert_eq!(
                    ctx.result.errors, expected_errors,
                    "allow_with_new_key={allow_with_new_key:?}, new_key={new_key}, input={input}"
                );
            }
        }
    }

    #[test]
    fn validate_yaml_deprecated_no_warning_conflict_continues_validation() {
        let schema = deprecated_no_warning_schema("new_key", Some(false));
        let (docs, errors) = parse("old_key: abc\nnew_key: new_value\n");
        assert_eq!(errors.as_slice(), []);
        assert_eq!(docs.len(), 1);
        let mut ctx = Context::new(None);
        let _ = schema.validate(&docs[0], &mut ctx);

        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(ctx.result.warnings.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![
                Feedback {
                    source: None,
                    path: vec!["old_key".into()].into(),
                    span: Some(SourceSpan { start: 0, end: 7 }),
                    issue: Violation::DeprecatedConflict {
                        other_path: "new_key".into(),
                        url: Some("https://example.com/migration".into()).into(),
                    }
                    .into(),
                },
                Feedback {
                    source: None,
                    path: vec!["old_key".into()].into(),
                    span: Some(SourceSpan { start: 9, end: 12 }),
                    issue: Violation::LengthBelowMinimum {
                        minimum: 5,
                        found: 3,
                    }
                    .into(),
                },
            ]
        );
    }

    // Tests that when allow_with_new_key is true, using both the deprecated key
    // and the new key simultaneously does NOT produce a DeprecatedConflict error.
    #[test]
    fn validate_key_deprecated_with_allow_with_new_key_ok() {
        let schema: SourceDict = SourceDict::deserialize(serde_json::json!({
            "keys": {
                "old_key": {
                    "type": "str",
                    "deprecation": {
                        "warning": true,
                        "new_key": "new_key",
                        "allow_with_new_key": true,
                        "remove_in_version": "2.0.0",
                    }
                },
                "new_key": {
                    "type": "str"
                }
            }
        }))
        .unwrap();
        let input = serde_json::json!({"old_key": "old_value", "new_key": "new_value"});
        let mut ctx = Context::new(None);
        schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        // Should have a deprecation warning
        assert_eq!(
            ctx.result.warnings,
            vec![Feedback {
                source: None,
                path: vec!["old_key".into()].into(),
                span: None,
                issue: WarningIssue::Deprecated(Deprecated {
                    path: vec!["old_key".into()].into(),
                    replacement: Some("new_key".into()).into(),
                    version: Some("2.0.0".into()).into(),
                    url: None.into()
                })
            }]
        );
        // Should NOT have a DeprecatedConflict error
        assert_eq!(ctx.result.errors.as_slice(), []);
    }

    // Tests that when allow_with_new_key is not set (None/undefined), using both the
    // deprecated key and the new key simultaneously DOES produce a DeprecatedConflict error.
    // This tests the default behavior when the field is omitted.
    #[test]
    fn validate_key_deprecated_without_allow_with_new_key_err() {
        let schema: SourceDict = SourceDict::deserialize(serde_json::json!({
            "keys": {
                "old_key": {
                    "type": "str",
                    "deprecation": {
                        "warning": true,
                        "new_key": "new_key",
                        "remove_in_version": "2.0.0",
                    }
                },
                "new_key": {
                    "type": "str"
                }
            }
        }))
        .unwrap();
        let input = serde_json::json!({"old_key": "old_value", "new_key": "new_value"});
        let mut ctx = Context::new(None);
        schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        // Should have a deprecation warning
        assert_eq!(
            ctx.result.warnings,
            vec![Feedback {
                source: None,
                path: vec!["old_key".into()].into(),
                span: None,
                issue: WarningIssue::Deprecated(Deprecated {
                    path: vec!["old_key".into()].into(),
                    replacement: Some("new_key".into()).into(),
                    version: Some("2.0.0".into()).into(),
                    url: None.into()
                })
            }]
        );
        // Should have a DeprecatedConflict error
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["old_key".into()].into(),
                span: None,
                issue: Violation::DeprecatedConflict {
                    other_path: "new_key".into(),
                    url: None.into()
                }
                .into()
            }]
        );
    }

    // Tests that when allow_with_new_key is explicitly set to false, using both the
    // deprecated key and the new key simultaneously DOES produce a DeprecatedConflict error.
    #[test]
    fn validate_key_deprecated_with_allow_with_new_key_false_err() {
        let schema: SourceDict = SourceDict::deserialize(serde_json::json!({
            "keys": {
                "old_key": {
                    "type": "str",
                    "deprecation": {
                        "warning": true,
                        "new_key": "new_key",
                        "allow_with_new_key": false,
                        "remove_in_version": "2.0.0",
                    }
                },
                "new_key": {
                    "type": "str"
                }
            }
        }))
        .unwrap();
        let input = serde_json::json!({"old_key": "old_value", "new_key": "new_value"});
        let mut ctx = Context::new(None);
        schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        // Should have a deprecation warning
        assert_eq!(
            ctx.result.warnings,
            vec![Feedback {
                source: None,
                path: vec!["old_key".into()].into(),
                span: None,
                issue: WarningIssue::Deprecated(Deprecated {
                    path: vec!["old_key".into()].into(),
                    replacement: Some("new_key".into()).into(),
                    version: Some("2.0.0".into()).into(),
                    url: None.into()
                })
            }]
        );
        // Should have a DeprecatedConflict error
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["old_key".into()].into(),
                span: None,
                issue: Violation::DeprecatedConflict {
                    other_path: "new_key".into(),
                    url: None.into()
                }
                .into()
            }]
        );
    }

    #[test]
    fn validate_key_deprecated_with_new_key_under_list_err() {
        let schema: SourceDict = SourceDict::deserialize(serde_json::json!({
            "keys": {
                "old_key": {
                    "type": "str",
                    "deprecation": {
                        "warning": true,
                        "new_key": "methods.group",
                        "remove_in_version": "2.0.0"
                    }
                },
                "methods": {
                    "type": "list",
                    "items": {
                        "type": "dict",
                        "keys": {
                            "group": {
                                "type": "str"
                            }
                        }
                    }
                }
            }
        }))
        .unwrap();
        let input = serde_json::json!({
            "old_key": "old_value",
            "methods": [{"group": "new_value"}]
        });
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);

        assert_eq!(
            ctx.result.warnings,
            vec![Feedback {
                source: None,
                path: vec!["old_key".into()].into(),
                span: None,
                issue: WarningIssue::Deprecated(Deprecated {
                    path: vec!["old_key".into()].into(),
                    replacement: Some("methods.group".into()).into(),
                    version: Some("2.0.0".into()).into(),
                    url: None.into()
                })
            }]
        );
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["old_key".into()].into(),
                span: None,
                issue: Violation::DeprecatedConflict {
                    other_path: "methods.group".into(),
                    url: None.into()
                }
                .into()
            }]
        );
    }

    #[test]
    fn validate_key_required_ok() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr {
                    base: Base {
                        required: Some(true),
                        ..Default::default()
                    },
                    ..Default::default()
                }
                .into(),
            )])),
            ..Default::default()
        };
        // Bool input for a SourceStr field - coerced to "True"
        let input = serde_json::json!({ "foo": true });
        let configuration = Configuration {
            return_coercion_infos: true,
            return_coerced_data: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let coerced = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(
            ctx.result.infos,
            vec![Feedback {
                source: None,
                path: vec!["foo".into()].into(),
                span: None,
                issue: CoercionNote {
                    found: true.into(),
                    made: "True".into()
                }
                .into()
            }]
        );
        assert_eq!(coerced, Some(serde_json::json!({ "foo": "True" })));
    }

    #[test]
    fn validate_key_required_err() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr {
                    base: Base {
                        required: Some(true),
                        ..Default::default()
                    },
                    ..Default::default()
                }
                .into(),
            )])),
            ..Default::default()
        };
        let input = serde_json::json!({});
        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec![].into(),
                span: None,
                issue: Violation::MissingRequiredKey { key: "foo".into() }.into()
            }]
        );
    }

    #[test]
    fn validate_key_required_relaxed_root_dict_ok() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr {
                    base: Base {
                        required: Some(true),
                        ..Default::default()
                    },
                    ..Default::default()
                }
                .into(),
            )])),
            ..Default::default()
        };
        let input = serde_json::json!({});
        let configuration = Configuration {
            ignore_required_keys_on_root_dict: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let _ = schema.validate(&input, &mut ctx);
        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(ctx.result.infos.as_slice(), []);
    }

    #[test]
    fn validate_key_required_relaxed_root_dict_err() {
        let schema = SourceDict {
            keys: Some(OrderMap::from_iter([(
                "foo".parse().unwrap(),
                SourceStr {
                    base: Base {
                        required: Some(true),
                        ..Default::default()
                    },
                    ..Default::default()
                }
                .into(),
            )])),
            ..Default::default()
        };
        let input = serde_json::json!({});
        let configuration = Configuration {
            ignore_required_keys_on_root_dict: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        // Using a deeper path and see that we still get the error even though we relax for the root dict.
        let mut state = ValidationState::with_path("deeper".into());
        let _ = crate::validation::test_utils::validate_test_schema_with_state(
            &SourceSchema::Dict(schema),
            &input,
            &mut ctx,
            &mut state,
        );
        assert_eq!(ctx.result.infos.as_slice(), []);
        assert_eq!(
            ctx.result.errors,
            vec![Feedback {
                source: None,
                path: vec!["deeper".into()].into(),
                span: None,
                issue: Violation::MissingRequiredKey { key: "foo".into() }.into()
            }]
        );
    }

    #[test]
    fn validate_avd_design_with_eos_config_keys_warning() {
        // Test that when validating AVD Design schema with warn_eos_config_keys enabled,
        // if a top-level key from EOS Config is present in the input, a warning is emitted.
        let store = get_test_store();
        let input = serde_json::json!({
            "key3": "valid_avd_design_key",
            "key1": "this_is_an_eos_config_key",
            "key2": "another_eos_config_key"
        });

        let configuration = Configuration {
            warn_eos_config_keys: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let schema = store.get("avd_design").unwrap();
        let _ = schema.validate(&input, &mut ctx);

        // Should have warnings for key1 and key2
        assert_eq!(ctx.result.warnings.len(), 2);
        assert!(ctx.result.warnings.iter().any(|w| {
            matches!(&w.issue, WarningIssue::IgnoredEosConfigKey(_)) && w.path.to_string() == "key1"
        }));
        assert!(ctx.result.warnings.iter().any(|w| {
            matches!(&w.issue, WarningIssue::IgnoredEosConfigKey(_)) && w.path.to_string() == "key2"
        }));
    }

    #[test]
    fn validate_avd_design_without_eos_config_keys_no_warning() {
        // Test that when validating AVD Design with only valid AVD Design keys,
        // no warning is emitted even with warn_eos_config_keys enabled.
        let store = get_test_store();
        let input = serde_json::json!({
            "key3": "valid_avd_design_key"
        });

        let configuration = Configuration {
            warn_eos_config_keys: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let schema = store.get("avd_design").unwrap();
        let _ = schema.validate(&input, &mut ctx);

        // Should have no warnings
        assert_eq!(ctx.result.warnings.as_slice(), []);
    }

    #[test]
    fn validate_eos_config_no_warning() {
        // Test that when validating EOS Config, no warning is emitted
        // (the warn_eos_config_keys flag is only used when validating AVD Design).
        // AVD Design keys are ignored.
        let store = get_test_store();
        let input = serde_json::json!({
            "key1": "valid_key",
            "key2": "another_valid_key",
            "key3": "valid_avd_design_key",
        });

        // Don't set warn_eos_config_keys since we're validating eos_config
        let mut ctx = Context::new(None);
        let schema = store.get("eos_config").unwrap();
        let _ = schema.validate(&input, &mut ctx);

        // Should have no warnings
        assert_eq!(ctx.result.warnings.as_slice(), []);
    }

    #[test]
    fn validate_avd_design_with_shared_key_no_warning() {
        // Test that when a key exists in BOTH AVD Design and EOS Config,
        // no warning is emitted - the key should be validated normally.
        let store = get_test_store();
        let input = serde_json::json!({
            "key3": "shared_key_value"  // key3 exists in both schemas
        });

        let configuration = Configuration {
            warn_eos_config_keys: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let schema = store.get("avd_design").unwrap();
        let _ = schema.validate(&input, &mut ctx);

        // Should have no warnings since key3 exists in both schemas
        assert_eq!(ctx.result.warnings.as_slice(), []);
    }

    #[test]
    fn validate_avd_design_with_eos_cli_config_gen_role_keys_no_warning() {
        // Test that the special eos_cli_config_gen role keys are ignored without warnings.
        let store = get_test_store();
        let input = serde_json::json!({
            "key3": "valid_avd_design_key",
            "avd_structured_config_file_format": "should be ignored",
            "custom_templates": "should be ignored",
            "eos_cli_config_gen_configuration": "should be ignored",
            "eos_cli_config_gen_documentation": "should be ignored",
            "eos_cli_config_gen_keep_tmp_files": "should be ignored",
            "eos_cli_config_gen_tmp_dir": "should be ignored",
            "eos_cli_config_gen_validate_inputs_batch_size": "should be ignored",
            "read_structured_config_from_file": "should be ignored",
        });

        let configuration = Configuration {
            warn_eos_config_keys: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));
        let schema = store.get("avd_design").unwrap();
        let _ = schema.validate(&input, &mut ctx);

        // Should have no warnings - these special keys are silently ignored
        assert_eq!(ctx.result.warnings.as_slice(), []);
        // Should have no errors either
        assert_eq!(ctx.result.errors.as_slice(), []);
    }

    #[test]
    fn validate_no_schema_keys_preserves_input_when_coercing() {
        let schema = SourceDict::default();
        let input = serde_json::json!({
            "foo": 123,
            "nested": {
                "bar": true
            }
        });

        let configuration = Configuration {
            return_coerced_data: true,
            ..Default::default()
        };
        let mut ctx = Context::new(Some(&configuration));

        let coerced = schema.validate(&input, &mut ctx);

        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(coerced, Some(input));
    }

    #[test]
    fn validate_dynamic_key_deprecated_ok() {
        let schema: SourceRootDict = SourceRootDict::deserialize(serde_json::json!({
            "keys": {
            "node_type_keys": {
                    "type": "list",
                    "items": {
                        "type": "dict",
                        "keys": {
                            "key": {
                                "type": "str"
                            }
                        }
                    }
                }
            },
            "dynamic_keys": {
                "node_type_keys.key": {
                    "type": "int",
                    "deprecation": {
                        "warning": true,
                        "remove_in_version": "1.2.3"
                    }
                }
            },
            "allow_other_keys": true
        }))
        .unwrap();

        let input = serde_json::json!({
            "node_type_keys": [{"key": "dynkey1"}],
            "dynkey1": 5
        });

        let mut ctx = Context::new(None);
        let _ = schema.validate(&input, &mut ctx);

        assert_eq!(ctx.result.errors.as_slice(), []);
        assert_eq!(
            ctx.result.warnings,
            vec![Feedback {
                source: None,
                path: vec!["dynkey1".into()].into(),
                span: None,
                issue: WarningIssue::Deprecated(Deprecated {
                    path: vec!["dynkey1".into()].into(),
                    replacement: None.into(),
                    version: Some("1.2.3".into()).into(),
                    url: None.into(),
                })
            }]
        );
    }
    fn prefix_validation_store() -> avdschema::Store {
        avdschema::Store::from_json(
            r#"{
                "test": {
                    "type": "dict",
                    "keys": {
                        "prefixes": {
                            "type": "list",
                            "items": {"type": "str"},
                            "default": ["default_"]
                        },
                        "number": {"type": "int", "max": 100},
                        "closed_suffixes": {
                            "type": "dict",
                            "keys": {"name": {"type": "str", "required": true}}
                        },
                        "open_suffixes": {"type": "dict", "allow_other_keys": true}
                    },
                    "prefix_keys": [
                        {"prefixes": ["patch_"], "include_suffix_in_data": false, "relaxed_validation": true, "schema_ref": "test#/keys/closed_suffixes"},
                        {"prefixes": ["strict_"], "include_suffix_in_data": false, "schema_ref": "test#/keys/closed_suffixes"},
                        {
                            "prefixes_key": "prefixes",
                            "include_suffix_in_data": false,
                            "schema_ref": "test#/keys/number"
                        },
                        {
                            "prefixes": ["closed_"],
                            "include_suffix_in_data": true,
                            "schema_ref": "test#/keys/closed_suffixes"
                        },
                        {
                            "prefixes": ["open_"],
                            "include_suffix_in_data": true,
                            "schema_ref": "test#/keys/open_suffixes"
                        }
                    ],
                    "allow_other_keys": false
                }
            }"#,
        )
        .unwrap()
    }

    #[test]
    fn validate_prefix_keys_from_input_and_defaults() {
        let store = prefix_validation_store();
        let input = serde_json::json!({
            "prefixes": ["custom_"],
            "custom_high": 101,
            "custom_wrong": "not an integer",
            "custom_coerced": "42"
        });
        let configuration = Configuration {
            return_coerced_data: true,
            return_coercion_infos: true,
            ..Default::default()
        };
        let result = store
            .validate_value(&input, "test", Some(&configuration))
            .unwrap();
        let mut expected = input;
        expected["custom_coerced"] = 42.into();
        assert_eq!(result.coerced, Some(expected));
        assert_eq!(result.result.infos.len(), 1);

        assert_eq!(
            result.result.errors,
            vec![
                Feedback {
                    path: vec!["custom_high".into()].into(),
                    span: None,
                    source: None,
                    issue: Violation::ValueAboveMaximum {
                        maximum: 100,
                        found: 101,
                    }
                    .into(),
                },
                Feedback {
                    path: vec!["custom_wrong".into()].into(),
                    span: None,
                    source: None,
                    issue: Violation::InvalidType {
                        expected: Type::Int,
                        found: Type::Str,
                    }
                    .into(),
                },
            ]
        );

        let default_input = serde_json::json!({"default_value": 101});
        let default_result = store.validate_value(&default_input, "test", None).unwrap();
        assert_eq!(
            default_result.result.errors,
            vec![Feedback {
                path: vec!["default_value".into()].into(),
                span: None,
                source: None,
                issue: Violation::ValueAboveMaximum {
                    maximum: 100,
                    found: 101,
                }
                .into(),
            }]
        );
    }

    #[test]
    fn validate_prefix_key_suffix_contract() {
        let store = prefix_validation_store();
        let invalid_value = serde_json::json!({"closed_name": []});
        let invalid_value_result = store.validate_value(&invalid_value, "test", None).unwrap();
        assert_eq!(
            invalid_value_result.result.errors,
            vec![Feedback {
                path: vec!["closed_name".into()].into(),
                span: None,
                source: None,
                issue: Violation::InvalidType {
                    expected: Type::Str,
                    found: Type::List,
                }
                .into(),
            }]
        );

        let invalid_suffix = serde_json::json!({"closed_unknown": "value"});
        let invalid_suffix_result = store.validate_value(&invalid_suffix, "test", None).unwrap();
        assert_eq!(
            invalid_suffix_result.result.errors,
            vec![Feedback {
                path: vec!["closed_unknown".into()].into(),
                span: None,
                source: None,
                issue: Violation::UnexpectedKey().into(),
            }]
        );

        let allowed_suffix = serde_json::json!({"open_unknown": "value"});
        let allowed_suffix_result = store.validate_value(&allowed_suffix, "test", None).unwrap();
        assert_eq!(allowed_suffix_result.result.errors.as_slice(), []);
    }

    #[test]
    fn dynamic_and_prefix_keys_validate_coercible_names_in_json_and_yaml() {
        let store = avdschema::Store::from_json(&serde_json::json!({"test": {
            "type": "dict",
            "keys": {
                "prefixes": {"type": "list", "items": {"type": "str"}},
                "network_services_keys": {"type": "list", "items": {"type": "dict", "keys": {"name": {"type": "str"}}}}
            },
            "$defs": {"number": {"type": "int"}},
            "dynamic_keys": {"network_services_keys.name": {"type": "int"}},
            "prefix_keys": [{"prefixes_key": "prefixes", "include_suffix_in_data": false, "schema_ref": "test#/$defs/number"}]
        }}).to_string()).unwrap();
        let input = serde_json::json!({
            "prefixes": [123, true, 1.5],
            "network_services_keys": [{"name": 123}, {"name": true}, {"name": 1.5}],
            "123": [], "True": [], "1.5": [],
            "123_value": [], "True_value": [], "1.5_value": [], "1234": []
        });
        let json_errors = store
            .validate_value(&input, "test", None)
            .unwrap()
            .result
            .errors;
        let input_text = input.to_string();
        let (yaml, parse_errors) = parse(&input_text);
        assert_eq!(parse_errors.as_slice(), []);
        let yaml_errors = store
            .validate_value(&yaml[0], "test", None)
            .unwrap()
            .result
            .errors;
        for errors in [json_errors, yaml_errors] {
            assert_eq!(errors.len(), 7);
            for (error, key) in errors.iter().zip([
                "123",
                "True",
                "1.5",
                "123_value",
                "True_value",
                "1.5_value",
                "1234",
            ]) {
                assert_eq!(error.path, vec![key.to_owned()].into());
                assert_eq!(
                    error.issue,
                    Violation::InvalidType {
                        expected: Type::Int,
                        found: Type::List
                    }
                    .into()
                );
            }
        }
    }

    #[test]
    fn relaxed_validation_defers_deprecation_conflicts_but_keeps_warnings() {
        let store = avdschema::Store::from_json(r#"{
            "target": {"type": "dict", "keys": {
                "old": {"type": "str", "deprecation": {"warning": true, "new_key": "new"}},
                "new": {"type": "str"}
            }},
            "test": {"type": "dict", "keys": {
                "normal": {"type": "dict", "$ref": "target#"},
                "patch": {"type": "dict", "$ref": "target#", "relaxed_validation": true}
            }, "prefix_keys": [
                {"prefixes": ["patch_"], "include_suffix_in_data": true, "relaxed_validation": true, "schema_ref": "target#"},
                {"prefixes": ["strict.λ_"], "include_suffix_in_data": true, "schema_ref": "target#"}
            ]}
        }"#).unwrap();
        let input = serde_json::json!({
            "normal": {"old": "x", "new": "y"},
            "patch": {"old": "x", "new": "y"},
            "patch_old": "x", "patch_new": "y",
            "strict.λ_old": "x", "strict.λ_new": "y"
        });
        let result = store.validate_value(&input, "test", None).unwrap().result;
        assert_eq!(
            result.errors,
            vec![
                Feedback {
                    path: vec!["normal".into(), "old".into()].into(),
                    span: None,
                    source: None,
                    issue: Violation::DeprecatedConflict {
                        other_path: "new".into(),
                        url: None.into()
                    }
                    .into()
                },
                Feedback {
                    path: vec!["strict.λ_old".into()].into(),
                    span: None,
                    source: None,
                    issue: Violation::DeprecatedConflict {
                        other_path: vec!["strict.λ_new".into()].into(),
                        url: None.into()
                    }
                    .into()
                },
            ]
        );
        assert_eq!(result.warnings.len(), 4);
        for (warning, path, replacement) in [
            (
                &result.warnings[0],
                vec!["normal".to_owned(), "old".to_owned()],
                "new",
            ),
            (
                &result.warnings[1],
                vec!["patch".to_owned(), "old".to_owned()],
                "new",
            ),
            (
                &result.warnings[2],
                vec!["patch_old".to_owned()],
                "patch_new",
            ),
            (
                &result.warnings[3],
                vec!["strict.λ_old".to_owned()],
                "strict.λ_new",
            ),
        ] {
            assert_eq!(warning.path, path.into());
            let WarningIssue::Deprecated(deprecated) = &warning.issue else {
                panic!("expected deprecation warning")
            };
            assert_eq!(deprecated.replacement, Some(replacement.to_owned()).into());
        }
        // Full validation of the assembled target still enforces the deferred check.
        let final_result = store
            .validate_value(&input["patch"], "target", None)
            .unwrap();
        assert_eq!(final_result.result.errors.len(), 1);
        assert!(matches!(
            final_result.result.errors[0].issue,
            crate::feedback::ErrorIssue::Violation(Violation::DeprecatedConflict { .. })
        ));
    }

    #[test]
    fn prefix_relaxed_validation_is_scoped_and_preserves_type_checks() {
        let store = prefix_validation_store();
        let input = serde_json::json!({
            "patch_missing": {}, "patch_value": {"name": []}, "closed_suffixes": {}, "strict_value": {}
        });
        let result = store.validate_value(&input, "test", None).unwrap();
        assert_eq!(
            result.result.errors,
            vec![
                Feedback {
                    path: vec!["patch_value".into(), "name".into()].into(),
                    span: None,
                    source: None,
                    issue: Violation::InvalidType {
                        expected: Type::Str,
                        found: Type::List
                    }
                    .into()
                },
                Feedback {
                    path: vec!["closed_suffixes".into()].into(),
                    span: None,
                    source: None,
                    issue: Violation::MissingRequiredKey { key: "name".into() }.into()
                },
                Feedback {
                    path: vec!["strict_value".into()].into(),
                    span: None,
                    source: None,
                    issue: Violation::MissingRequiredKey { key: "name".into() }.into()
                },
            ]
        );
    }
}
