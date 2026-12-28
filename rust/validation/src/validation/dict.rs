// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::borrow::Borrow as _;
use std::borrow::Cow;
use std::ops::ControlFlow;

use avdschema::DeprecationView;
use avdschema::DictView;

use super::NodeValidation;
use super::conformance::invalid_type;
use crate::context::Context;
use crate::context::ValidationState;
use crate::feedback::Deprecated;
use crate::feedback::IgnoredEosConfigKey;
use crate::feedback::Removed;
use crate::feedback::Type;
use crate::feedback::Violation;
use crate::validatable::ValidatableMapping;
use crate::validatable::ValidatableValue;

// This must be kept up to date when adding role keys in eos_config schema.
// TODO: Eventually this will go away as we stop warning.
const EOS_CLI_CONFIG_GEN_ROLE_KEYS: [&str; 8] = [
    "avd_structured_config_file_format",
    "custom_templates",
    "eos_cli_config_gen_configuration",
    "eos_cli_config_gen_documentation",
    "eos_cli_config_gen_keep_tmp_files",
    "eos_cli_config_gen_tmp_dir",
    "eos_cli_config_gen_validate_inputs_batch_size",
    "read_structured_config_from_file",
];

/// Apply unknown-key diagnostics after static, dynamic, and custom resolution have failed.
///
/// Ignore underscore-prefixed keys. Reject other keys when the dictionary disallows
/// them, or use the optional EOS target to warn about ignored EOS configuration keys,
/// excluding the recognized role-control keys.
pub(crate) fn validate_unknown_key(
    schema: DictView<'_>,
    state: &ValidationState<'_>,
    input_key: &str,
    key_location: (Option<crate::feedback::SourceSpan>, Option<&str>),
    eos_config_schema: Option<DictView<'_>>,
    ctx: &mut Context,
) {
    if input_key.starts_with('_') {
        return;
    }
    let (key_span, key_source) = key_location;
    if !schema.allow_other_keys() {
        ctx.add_error_with_span(state, key_span, key_source, Violation::UnexpectedKey());
    } else if let Some(eos_config_schema) = eos_config_schema
        && eos_config_schema.key(input_key).is_some()
        && !EOS_CLI_CONFIG_GEN_ROLE_KEYS.contains(&input_key)
    {
        ctx.add_warning_with_span(state, key_span, key_source, IgnoredEosConfigKey {});
    }
}

/// Validate the mapping node before recursively validating its values.
///
/// Required keys are checked by [`validate_consistency`] to preserve the
/// existing diagnostic order around eager child traversal.
///
/// Returns [`NodeValidation::Valid`] with a mapping view when traversal may
/// continue, [`NodeValidation::Null`] for an accepted null, or
/// [`NodeValidation::Invalid`] after recording an invalid-type diagnostic.
pub(crate) fn validate_conformance<'a, V: ValidatableValue>(
    _schema: DictView<'_>,
    value: &'a V,
    ctx: &mut Context,
    state: &mut ValidationState<'_>,
) -> NodeValidation<V::Mapping<'a>> {
    if let Some(mapping) = value.as_mapping() {
        validate_duplicate_keys(&mapping, ctx, state);
        NodeValidation::Valid(mapping)
    } else {
        invalid_type(value, ctx, state, Type::Dict)
    }
}

/// Complete mapping-node validation after recursive child validation.
pub(crate) fn validate_consistency<'a, M: ValidatableMapping<'a>>(
    schema: DictView<'_>,
    value: &M::Value,
    input: &M,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    validate_required_keys(schema, value, input, ctx, state);
}

/// Report backend-discovered duplicate mapping keys at each original source location.
fn validate_duplicate_keys<'a, M: ValidatableMapping<'a>>(
    input: &M,
    ctx: &mut Context,
    state: &mut ValidationState<'_>,
) {
    for duplicate_key in input.duplicate_keys() {
        state.path.push(duplicate_key.key.to_owned());
        for (source, span) in duplicate_key.locations {
            ctx.add_error_with_span(state, span, source, Violation::DuplicateKey());
        }
        state.path.pop();
    }
}

/// Report missing required static keys unless relaxed validation or root configuration defers them.
fn validate_required_keys<'a, M: ValidatableMapping<'a>>(
    schema: DictView<'_>,
    value: &M::Value,
    input: &M,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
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

/// Enforce lifecycle policy before visiting a key's value.
///
/// A removed key stops traversal only when its historical warning gate is enabled.
/// Warnings belong to conformance; replacement coexistence is checked separately.
/// Break when a removed-key error requires skipping value validation.
pub(crate) fn validate_deprecation_conformance(
    deprecation: DeprecationView<'_>,
    key_span: Option<crate::feedback::SourceSpan>,
    key_source: Option<&str>,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) -> ControlFlow<()> {
    if !deprecation.warning() {
        return ControlFlow::Continue(());
    }
    if deprecation.removed() {
        ctx.add_error_with_span(
            state,
            key_span,
            key_source,
            Violation::Removed(removed_from_view(state, deprecation)),
        );
        ControlFlow::Break(())
    } else {
        ctx.add_warning_with_span(
            state,
            key_span,
            key_source,
            deprecated_from_view(state, deprecation),
        );
        ControlFlow::Continue(())
    }
}

/// Check a deprecated key against replacements in the resolved parent mapping.
///
/// Removed keys never run coexistence checks, even when their warning gate is off.
pub(crate) fn validate_deprecation_consistency<'a, M: ValidatableMapping<'a>>(
    deprecation: DeprecationView<'_>,
    key_span: Option<&crate::feedback::SourceSpan>,
    key_source: Option<&str>,
    parent_dict_input: &M,
    ctx: &mut Context,
    state: &ValidationState<'_>,
) {
    if !deprecation.removed()
        && !state.relaxed_validation
        && !deprecation.allow_with_new_key()
        && let Some(schema_new_key) = deprecation.new_key()
    {
        // Split the new_key on ' or ' in case of multiple new keys.
        schema_new_key.split(" or ").for_each(|new_key| {
            let mut path_parts = new_key.split('.');
            if let Some(root_key) = path_parts.next()
                && let Some(root_value) = parent_dict_input.get(root_key)
            {
                let rest_of_path: Vec<_> = path_parts.collect();
                let exists = if rest_of_path.is_empty() {
                    true
                } else {
                    root_value.borrow().path_exists(&rest_of_path.join("."))
                };
                if exists {
                    ctx.add_error_with_span(
                        state,
                        key_span.cloned(),
                        key_source,
                        Violation::DeprecatedConflict {
                            other_path: new_key.into(),
                            url: deprecation.url().map(ToOwned::to_owned).into(),
                        },
                    );
                }
            }
        });
    }
}

/// Build a deprecation warning using the original path and the current replacement context.
fn deprecated_from_view(
    state: &ValidationState<'_>,
    deprecation: DeprecationView<'_>,
) -> Deprecated {
    Deprecated::from_parts(
        &state.path,
        replacement(deprecation, state.key_prefix.unwrap_or_default()).as_deref(),
        deprecation.remove_in_version(),
        deprecation.url(),
    )
}

/// Build a removed-key error with its contextual replacement and upgrade metadata.
fn removed_from_view(state: &ValidationState<'_>, deprecation: DeprecationView<'_>) -> Removed {
    Removed::from_parts(
        &state.path,
        replacement(deprecation, state.key_prefix.unwrap_or_default()).as_deref(),
        deprecation.remove_in_version(),
        deprecation.url(),
        deprecation.upgrade_handler(),
    )
}

/// Borrow the schema's replacement text or prefix each ` or `-separated alternative.
///
/// Prefixes apply to replacement paths for the custom root key. Nested checks receive
/// empty prefix context because their parent path already identifies the custom subtree.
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
    use crate::validation::store::StoreValidateInput as _;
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
                contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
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
                DynamicKeySource::NodeTypes,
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
                DynamicKeySource::NodeTypes,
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
                    contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
                    source: None,
                    path: vec!["dynkey1".into(), "bad_key".into()].into(),
                    span: None,
                    issue: Violation::UnexpectedKey {}.into()
                },
                Feedback {
                    contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: Some(SourceSpan { start: 0, end: 3 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
                    source: None,
                    path: vec!["outer".into(), "inner".into()].into(),
                    span: Some(SourceSpan { start: 9, end: 14 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: Some(SourceSpan { start: 0, end: 3 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    contributing_locations: Vec::new(),
                    source: None,
                    path: vec!["foo".into()].into(),
                    span: Some(SourceSpan { start: 9, end: 12 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    contributing_locations: Vec::new(),
                    source: None,
                    path: vec!["baz".into()].into(),
                    span: Some(SourceSpan { start: 18, end: 21 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    contributing_locations: Vec::new(),
                    source: None,
                    path: vec!["baz".into()].into(),
                    span: Some(SourceSpan { start: 27, end: 30 }),
                    issue: Violation::DuplicateKey().into()
                },
                Feedback {
                    contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                        contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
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
                    contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
                contributing_locations: Vec::new(),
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
        let schema = store.get(avdschema::SchemaName::AvdDesign).unwrap();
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
        let schema = store.get(avdschema::SchemaName::AvdDesign).unwrap();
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
        let schema = store.get(avdschema::SchemaName::EosConfig).unwrap();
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
        let schema = store.get(avdschema::SchemaName::AvdDesign).unwrap();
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
        let schema = store.get(avdschema::SchemaName::AvdDesign).unwrap();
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
                contributing_locations: Vec::new(),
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

    fn custom_structured_configuration_store() -> avdschema::Store {
        avdschema::Store::from_json(r#"{
            "avd_design": {"type": "dict", "allow_other_keys": true, "keys": {
                "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}, "default": ["custom_"]},
                "normal": {"type": "dict", "$ref": "eos_config#"},
                "patch": {"type": "dict", "$ref": "eos_config#", "relaxed_validation": true},
                "nested": {"type": "dict", "keys": {"custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}}}},
                "network_services_keys": {"type": "list", "items": {"type": "dict", "keys": {"name": {"type": "str"}}}}
            }, "dynamic_keys": {"network_services_keys.name": {"type": "int"}}},
            "eos_config": {"type": "dict", "keys": {
                "number": {"type": "int", "max": 100},
                "settings": {"type": "dict", "keys": {
                    "name": {"type": "str", "required": true},
                    "old": {"type": "str", "deprecation": {"warning": true, "new_key": "name"}}
                }},
                "retired": {"type": "str", "deprecation": {"warning": true, "removed": true, "new_key": "new or settings.name"}},
                "old": {"type": "str", "deprecation": {"warning": true, "new_key": "new"}},
                "new": {"type": "str"}
            }}
        }"#).unwrap()
    }

    #[test]
    fn omit_unknown_root_keys_preserves_resolved_keys_and_nested_data() {
        let store = custom_structured_configuration_store();
        let input = serde_json::json!({
            "network_services_keys": [{"name": "dynamic"}], "dynamic": "7",
            "custom_number": "42", "normal": {"number": "5", "_nested": {"keep": true}},
            "unknown": {"large": [1, 2, 3]}, "_root": "also unknown"
        });
        let mut expected = serde_json::json!({
            "network_services_keys": [{"name": "dynamic"}], "dynamic": 7,
            "custom_number": 42, "normal": {"number": 5, "_nested": {"keep": true}}
        });
        let (yaml, errors) =
            yaml_parser::parse_with_source(&input.to_string(), Some(Arc::from("fragment")));
        assert_eq!(errors, []);
        for omit in [true, false] {
            if !omit {
                expected["unknown"] = input["unknown"].clone();
                expected["_root"] = input["_root"].clone();
            }
            let config = Configuration {
                omit_unknown_keys_on_root_dict: omit,
                return_coerced_data: true,
                ..Default::default()
            };
            let output = store
                .validate_value(&input, avdschema::SchemaName::AvdDesign, Some(&config))
                .unwrap();
            assert_eq!(output.result.errors, []);
            assert_eq!(output.coerced.unwrap(), expected);
            let yaml_output = store
                .validate_value(&yaml[0], avdschema::SchemaName::AvdDesign, Some(&config))
                .unwrap();
            assert_eq!(yaml_output.result.errors, []);
            let coerced = yaml_output.coerced.unwrap();
            assert_eq!(coerced.to_feedback_value(), expected.to_feedback_value());
            for key in ["custom_number", "normal"] {
                let value = coerced.get(key).unwrap();
                let original = yaml[0].get(key).unwrap();
                assert_eq!(value.source_span(), original.source_span());
                assert_eq!(value.source, original.source);
            }
        }
    }

    #[test]
    fn omit_unknown_root_keys_preserves_all_diagnostics() {
        let store = custom_structured_configuration_store();
        let (yaml, errors) = yaml_parser::parse_with_source(
            "number: 1\ncustom_old: old\ncustom_number: invalid\ncustom_unknown: 1\nunknown: 1\n1: allowed\nnormal: {unknown: 1}\n",
            Some(Arc::from("fragment")),
        );
        assert_eq!(errors, []);
        let baseline = Configuration {
            return_coerced_data: true,
            return_coercion_infos: true,
            warn_eos_config_keys: true,
            ..Default::default()
        };
        let original = store
            .validate_value(&yaml[0], avdschema::SchemaName::AvdDesign, Some(&baseline))
            .unwrap();
        assert_ne!(original.result.errors, []);
        assert_ne!(original.result.warnings, []);
        for return_coerced_data in [true, false] {
            let config = Configuration {
                omit_unknown_keys_on_root_dict: true,
                return_coerced_data,
                ..baseline.clone()
            };
            let output = store
                .validate_value(&yaml[0], avdschema::SchemaName::AvdDesign, Some(&config))
                .unwrap();
            assert_eq!(output.result.errors, original.result.errors);
            assert_eq!(output.result.warnings, original.result.warnings);
            assert_eq!(output.result.infos, original.result.infos);
            if let Some(coerced) = output.coerced {
                let expected = serde_json::json!({
                    "custom_old": "old", "custom_number": "invalid", "custom_unknown": 1,
                    "normal": {"unknown": 1}
                });
                assert_eq!(coerced.to_feedback_value(), expected.to_feedback_value());
            }
        }
    }

    #[test]
    fn omit_unknown_root_keys_handles_open_and_empty_dicts() {
        for schema in [
            serde_json::json!({"type": "dict"}),
            serde_json::json!({"type": "dict", "keys": {"nested": {"type": "dict"}}}),
        ] {
            let store =
                avdschema::Store::from_json(&serde_json::json!({"eos_config": schema}).to_string())
                    .unwrap();
            for input in [
                serde_json::json!({}),
                serde_json::json!({"nested": {"anything": 1}, "unknown": 2}),
            ] {
                let config = Configuration {
                    omit_unknown_keys_on_root_dict: true,
                    return_coerced_data: true,
                    ..Default::default()
                };
                let output = store
                    .validate_value(&input, avdschema::SchemaName::EosConfig, Some(&config))
                    .unwrap();
                let expected = if schema.get("keys").is_some() && input.get("nested").is_some() {
                    serde_json::json!({"nested": {"anything": 1}})
                } else {
                    serde_json::json!({})
                };
                assert_eq!(output.coerced, Some(expected));
                let baseline = Configuration {
                    return_coerced_data: true,
                    ..Default::default()
                };
                let original = store
                    .validate_value(&input, avdschema::SchemaName::EosConfig, Some(&baseline))
                    .unwrap();
                assert_eq!(original.coerced, Some(input));
                assert_eq!(output.result.errors, original.result.errors);
            }
        }
    }

    #[test]
    fn custom_structured_configuration_uses_input_and_default_prefixes() {
        let store = custom_structured_configuration_store();
        let configuration = Configuration {
            return_coerced_data: true,
            return_coercion_infos: true,
            ..Default::default()
        };
        for input in [
            serde_json::json!({"custom_number": "42"}),
            serde_json::json!({"custom_structured_configuration_prefix": [123], "123number": "42"}),
        ] {
            let mut expected = input.clone();
            let key = if input.get("custom_number").is_some() {
                "custom_number"
            } else {
                "123number"
            };
            expected[key] = 42.into();
            if expected
                .get("custom_structured_configuration_prefix")
                .is_some()
            {
                expected["custom_structured_configuration_prefix"] = serde_json::json!(["123"]);
            }
            let output = store
                .validate_value(
                    &input,
                    avdschema::SchemaName::AvdDesign,
                    Some(&configuration),
                )
                .unwrap();
            assert_eq!(output.result.errors.as_slice(), []);
            assert_eq!(output.coerced, Some(expected));
        }
        let output = store
            .validate_value(
                &serde_json::json!({"custom_number": 101, "custom_unknown": 1, "custom_": 1}),
                avdschema::SchemaName::AvdDesign,
                None,
            )
            .unwrap();
        assert_eq!(output.result.errors.len(), 3);
        assert_eq!(
            output.result.errors[0].issue,
            Violation::ValueAboveMaximum {
                maximum: 100,
                found: 101
            }
            .into()
        );
        for error in &output.result.errors[1..] {
            assert_eq!(error.issue, Violation::UnexpectedKey().into());
        }
    }

    #[test]
    fn repeated_custom_keys_keep_relaxed_validation_among_dynamic_keys() {
        let store = custom_structured_configuration_store();
        let output = store.validate_yaml(
            "network_services_keys: [{name: dynamic}]\ncustom_settings: {old: first}\ncustom_number: 42\ndynamic: 1\ncustom_settings: {old: second}\n",
            avdschema::SchemaName::AvdDesign,
            None,
        ).unwrap();
        let result = &output.documents.first().unwrap().result;
        assert_eq!(result.errors.len(), 2);
        for error in &result.errors {
            assert_eq!(error.issue, Violation::DuplicateKey().into());
        }
        assert_eq!(result.warnings.len(), 2);
        assert_eq!(
            result
                .resolved_root_keys
                .keys()
                .map(String::as_str)
                .collect::<std::collections::BTreeSet<_>>(),
            std::collections::BTreeSet::from(["custom_settings", "custom_number", "dynamic"])
        );
    }

    #[test]
    fn custom_prefix_coercion_does_not_coerce_dynamic_names_in_json_and_yaml() {
        let store = custom_structured_configuration_store();
        let input = serde_json::json!({
            "custom_structured_configuration_prefix": [123, true, 1.5],
            "network_services_keys": [{"name": 123}, {"name": true}, {"name": 1.5}],
            "123": [], "True": [], "1.5": [],
            "123number": [], "Truenumber": [], "1.5number": []
        });
        let json_errors = store
            .validate_value(&input, avdschema::SchemaName::AvdDesign, None)
            .unwrap()
            .result
            .errors;
        let input_text = input.to_string();
        let (yaml, parse_errors) = parse(&input_text);
        assert_eq!(parse_errors.as_slice(), []);
        let yaml_errors = store
            .validate_value(&yaml[0], avdschema::SchemaName::AvdDesign, None)
            .unwrap()
            .result
            .errors;
        for errors in [json_errors, yaml_errors] {
            assert_eq!(errors.len(), 6);
            for (error, key) in errors[..3].iter().zip(["123", "True", "1.5"]) {
                assert_eq!(error.path, vec![key.to_owned()].into());
                assert_eq!(error.issue, Violation::UnexpectedKey().into());
            }
            for (error, key) in errors[3..]
                .iter()
                .zip(["123number", "Truenumber", "1.5number"])
            {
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
    fn custom_structured_configuration_is_relaxed_and_scoped_to_the_input_root() {
        let store = custom_structured_configuration_store();
        let input = serde_json::json!({
            "custom_settings": {},
            "custom_number": [],
            "normal": {"settings": {}, "old": "x", "new": "y"},
            "patch": {"settings": {}, "old": "x", "new": "y"},
            "custom_old": "x", "custom_new": "y",
            "nested": {"custom_structured_configuration_prefix": ["custom_"], "custom_number": 1}
        });
        let result = store
            .validate_value(&input, avdschema::SchemaName::AvdDesign, None)
            .unwrap()
            .result;
        assert_eq!(
            result
                .errors
                .iter()
                .map(|error| error.path.clone())
                .collect::<Vec<_>>(),
            vec![
                vec!["custom_number".into()].into(),
                vec!["normal".into(), "settings".into()].into(),
                vec!["normal".into(), "old".into()].into(),
                vec!["nested".into(), "custom_number".into()].into(),
            ]
        );
        assert_eq!(
            result.errors[0].issue,
            Violation::InvalidType {
                expected: Type::Int,
                found: Type::List
            }
            .into()
        );
        assert_eq!(
            result.errors[1].issue,
            Violation::MissingRequiredKey { key: "name".into() }.into()
        );
        assert!(matches!(
            result.errors[2].issue,
            crate::feedback::ErrorIssue::Violation(Violation::DeprecatedConflict { .. })
        ));
        assert_eq!(result.errors[3].issue, Violation::UnexpectedKey().into());
        assert_eq!(result.warnings.len(), 3);
        let WarningIssue::Deprecated(deprecated) = &result.warnings[2].issue else {
            panic!("expected deprecation warning")
        };
        assert_eq!(deprecated.replacement, Some("custom_new".to_owned()).into());
        // Full validation of the final configuration enforces the deferred checks.
        let final_result = store
            .validate_value(&input["patch"], avdschema::SchemaName::EosConfig, None)
            .unwrap()
            .result;
        assert_eq!(final_result.errors.len(), 2);
    }

    #[test]
    fn custom_deprecation_suggestions_use_scoped_prefix_context_in_json_and_yaml() {
        let store = custom_structured_configuration_store();
        for (prefixes, prefix) in [
            (serde_json::json!(["custom_"]), "custom_"),
            (serde_json::json!([123]), "123"),
            (serde_json::json!(["cus", "custom_"]), "custom_"),
            (serde_json::json!(["pré_"]), "pré_"),
            (serde_json::json!([""]), ""),
        ] {
            let old = format!("{prefix}old");
            let settings = format!("{prefix}settings");
            let retired = format!("{prefix}retired");
            let mut input = serde_json::json!({
                "custom_structured_configuration_prefix": prefixes,
            });
            input[&old] = serde_json::json!("x");
            input[&settings] = serde_json::json!({"old": "x"});
            input[&retired] = serde_json::json!("x");
            // Check that the custom context does not escape into subsequent static keys.
            input["normal"] = serde_json::json!({"old": "x"});
            let (yaml, parse_errors) = parse(&input.to_string());
            assert_eq!(parse_errors.as_slice(), []);
            let json_result = store
                .validate_value(&input, avdschema::SchemaName::AvdDesign, None)
                .unwrap()
                .result;
            let yaml_result = store
                .validate_value(&yaml[0], avdschema::SchemaName::AvdDesign, None)
                .unwrap()
                .result;
            for result in [json_result, yaml_result] {
                assert_eq!(result.warnings.len(), 3);
                for (warning, (path, replacement)) in result.warnings.iter().zip([
                    (vec![old.clone()], format!("{prefix}new")),
                    (vec![settings.clone(), "old".into()], "name".to_owned()),
                    (vec!["normal".into(), "old".into()], "new".to_owned()),
                ]) {
                    assert_eq!(warning.path, path.into());
                    let WarningIssue::Deprecated(deprecated) = &warning.issue else {
                        panic!("expected deprecation warning")
                    };
                    assert_eq!(deprecated.replacement, Some(replacement).into());
                }
                assert_eq!(result.errors.len(), 1);
                assert_eq!(result.errors[0].path, vec![retired.clone()].into());
                assert_eq!(
                    store
                        .get_schema_info(
                            avdschema::SchemaName::AvdDesign,
                            std::slice::from_ref(&retired),
                            Some(&result.resolved_root_keys)
                        )
                        .unwrap()
                        .unwrap()
                        .schema_type,
                    "str"
                );
                let crate::feedback::ErrorIssue::Violation(Violation::Removed(removed)) =
                    &result.errors[0].issue
                else {
                    panic!("expected removed-key error")
                };
                assert_eq!(
                    removed.replacement,
                    Some(format!("{prefix}new or {prefix}settings.name")).into()
                );
            }
        }
    }

    #[test]
    fn shared_schema_nodes_do_not_enable_custom_keys_on_other_roots_or_children() {
        let store = avdschema::Store::from_json(r#"{
            "avd_design": {"type": "dict", "keys": {
                "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}, "default": ["custom_"]}
            }},
            "cv_deploy": {"type": "dict", "$ref": "avd_design#"},
            "eos_designs_facts_protocol": {"type": "dict", "keys": {"nested": {"type": "dict", "$ref": "avd_design#"}}},
            "eos_config": {"type": "dict", "keys": {"number": {"type": "int"}}}
        }"#).unwrap();
        for (root, input, path, expected) in [
            (
                avdschema::SchemaName::AvdDesign,
                serde_json::json!({"custom_number": []}),
                vec!["custom_number"],
                Violation::InvalidType {
                    expected: Type::Int,
                    found: Type::List,
                },
            ),
            (
                avdschema::SchemaName::CvDeploy,
                serde_json::json!({"custom_number": []}),
                vec!["custom_number"],
                Violation::UnexpectedKey(),
            ),
            (
                avdschema::SchemaName::EosDesignsFactsProtocol,
                serde_json::json!({"nested": {"custom_number": []}}),
                vec!["nested", "custom_number"],
                Violation::UnexpectedKey(),
            ),
        ] {
            let (yaml, parse_errors) = parse(&input.to_string());
            assert_eq!(parse_errors.as_slice(), []);
            for result in [
                store.validate_value(&input, root, None).unwrap().result,
                store.validate_value(&yaml[0], root, None).unwrap().result,
            ] {
                assert_eq!(result.errors.len(), 1);
                assert_eq!(
                    result.errors[0].path,
                    path.iter()
                        .map(|key| (*key).to_owned())
                        .collect::<Vec<_>>()
                        .into()
                );
                assert_eq!(result.errors[0].issue, expected.clone().into());
            }
        }
    }
    #[test]
    fn shared_schema_nodes_do_not_enable_dynamic_keys_on_other_roots_or_children() {
        let store = avdschema::Store::from_json(r#"{
            "eos_config": {"type": "dict"},
            "avd_design": {"type": "dict", "keys": {
                "node_type_keys": {"type": "list", "items": {"type": "dict", "keys": {"key": {"type": "str"}}}}
            }, "dynamic_keys": {"node_type_keys.key": {"type": "int"}}},
            "cv_deploy": {"type": "dict", "$ref": "avd_design#"},
            "eos_designs_facts_protocol": {"type": "dict", "keys": {"nested": {"type": "dict", "$ref": "avd_design#"}}}
        }"#).unwrap();
        for (root, nested, expected) in [
            (
                "avd_design",
                false,
                Violation::InvalidType {
                    expected: Type::Int,
                    found: Type::List,
                },
            ),
            (
                "eos_designs",
                false,
                Violation::InvalidType {
                    expected: Type::Int,
                    found: Type::List,
                },
            ),
            ("cv_deploy", false, Violation::UnexpectedKey()),
            (
                "eos_designs_facts_protocol",
                true,
                Violation::UnexpectedKey(),
            ),
        ] {
            let value = serde_json::json!({"node_type_keys": [{"key": "dynamic"}], "dynamic": []});
            let value = if nested {
                serde_json::json!({"nested": value})
            } else {
                value
            };
            let (yaml, parse_errors) = parse(&value.to_string());
            assert_eq!(parse_errors.as_slice(), []);
            for result in [
                crate::validation::store::StoreValidate::validate_value(
                    &store,
                    &value,
                    root.parse().unwrap(),
                    None,
                )
                .unwrap()
                .result,
                crate::validation::store::StoreValidate::validate_value(
                    &store,
                    &yaml[0],
                    root.parse().unwrap(),
                    None,
                )
                .unwrap()
                .result,
            ] {
                assert_eq!(result.errors.len(), 1);
                let path: Vec<String> = if nested {
                    vec!["nested".into(), "dynamic".into()]
                } else {
                    vec!["dynamic".into()]
                };
                assert_eq!(result.errors[0].path, path.into());
                assert_eq!(result.errors[0].issue, expected.clone().into());
            }
        }
    }
}
