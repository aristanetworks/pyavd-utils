// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Exercise the shared rule groups and the conformance entrypoint.

use std::sync::Arc;

use avdschema::SchemaName;
use avdschema::SchemaView;
use avdschema::Store;
use serde_json::Value;
use serde_json::json;

use super::NodeValidation;
use super::conformance;
use super::consistency;
use super::list::validate_primary_key_uniqueness;
use crate::context::Configuration;
use crate::context::Context;
use crate::context::ValidationState;
use crate::feedback::ErrorIssue;
use crate::feedback::Type;
use crate::feedback::Violation;
use crate::validatable::ValidatableValue;
use crate::validation::store::StoreValidate as _;
use crate::validation::store::StoreValidateInput as _;
use crate::validation::store::validate_conformance;

fn store(field: &Value) -> Store {
    Store::from_json(&json!({"cv_deploy": {"type": "dict", "keys": {"value": field}}}).to_string())
        .unwrap()
}

fn field(store: &Store) -> SchemaView<'_> {
    let SchemaView::Dict(root) = store.get(SchemaName::CvDeploy).unwrap() else {
        panic!("expected dictionary root")
    };
    root.key("value").unwrap()
}

/// Project an incomplete selector fragment without inserting defaults or dropping YAML locations.
#[test]
fn conformance_projects_yaml_selectors_with_original_locations() {
    let store = Store::from_json(
        r#"{
            "eos_config": {"type": "dict"},
            "avd_design": {"type": "dict", "keys": {
                "node_type_keys": {"type": "list", "min_length": 2, "primary_key": "key", "items": {
                    "type": "dict", "keys": {
                        "key": {"type": "str", "convert_to_lower_case": true},
                        "label": {"type": "str", "required": true},
                        "role": {"type": "str", "required": true}
                    }
                }},
                "custom_structured_configuration_prefix": {
                    "type": "list", "items": {"type": "str"}, "default": ["custom_"]
                }
            }}
        }"#,
    )
    .unwrap();
    let SchemaView::AvdDesignRoot(root) = store.get(SchemaName::AvdDesign).unwrap() else {
        panic!("expected AVD Design root");
    };
    let (documents, errors) = yaml_parser::parse_with_source(
        "unrelated: {hostname: leaf1}\nnode_type_keys:\n  - key: LEAF\n    label: null\n",
        Some(Arc::from("fabric.yml")),
    );
    assert_eq!(errors.as_slice(), []);
    let input = documents.first().unwrap();
    let result = validate_conformance(
        &store,
        SchemaView::Dict(root.selector_dict()),
        input,
        Some(&Configuration {
            omit_unknown_keys_on_root_dict: true,
            ..Default::default()
        }),
    );

    assert_eq!(result.result.errors.as_slice(), []);
    let projected = result.coerced.unwrap();
    assert!(projected.get("unrelated").is_none());
    assert!(
        projected
            .get("custom_structured_configuration_prefix")
            .is_none()
    );
    let original = &input.get("node_type_keys").unwrap().as_sequence().unwrap()[0].node;
    let normalized = &projected
        .get("node_type_keys")
        .unwrap()
        .as_sequence()
        .unwrap()[0]
        .node;
    let key = normalized.get("key").unwrap();
    assert_eq!(key.as_str().as_deref(), Some("leaf"));
    assert_eq!(key.source().map(AsRef::as_ref), Some("fabric.yml"));
    assert_eq!(
        key.source_span(),
        original.get("key").unwrap().source_span()
    );
    assert!(key.source_span().is_some());
    assert!(normalized.get("label").unwrap().is_null());
    assert!(normalized.get("role").is_none());
}

/// Report duplicate primary keys before coercion even when consistency checks are deferred.
#[test]
fn conformance_rejects_duplicate_primary_keys_at_their_yaml_locations() {
    let store = store(&json!({
        "type": "list", "primary_key": "name", "items": {
            "type": "dict", "keys": {"name": {"type": "str"}}
        }
    }));
    let (documents, errors) = yaml_parser::parse_with_source(
        "- name: leaf\n- name: leaf\n",
        Some(Arc::from("fabric.yml")),
    );
    assert_eq!(errors.as_slice(), []);
    let output = validate_conformance(&store, field(&store), documents.first().unwrap(), None);
    assert!(output.coerced.is_none());
    let [first, second] = output.result.errors.as_slice() else {
        panic!("expected diagnostics for both original keys");
    };
    assert!(matches!(
        &first.issue,
        ErrorIssue::Violation(Violation::ValueNotUnique { .. })
    ));
    assert_eq!(first.path.to_string(), "[0].name");
    assert_eq!(second.path.to_string(), "[1].name");
    assert_eq!(first.source.as_deref(), Some("fabric.yml"));
    assert_eq!(second.source.as_deref(), Some("fabric.yml"));
    assert!(first.span.is_some() && second.span.is_some());
    assert_ne!(first.span, second.span);
}

#[test]
fn missing_required_keys_are_consistency_without_materializing_defaults() {
    let store = store(&json!({"type": "dict", "keys": {
        "name": {"type": "str", "required": true, "default": "fallback"}
    }}));
    let SchemaView::Dict(schema) = field(&store) else {
        panic!("expected dictionary")
    };
    let input = json!({});
    let mut ctx = Context::new(None);
    let mut state = ValidationState::default();
    let NodeValidation::Valid(mapping) =
        conformance::validate_dict(schema, &input, &mut ctx, &mut state)
    else {
        panic!("partial dictionary should conform")
    };
    assert_eq!(ctx.result.errors.as_slice(), []);
    consistency::validate_dict(schema, &input, &mapping, &mut ctx, &state);
    assert_eq!(ctx.result.errors.len(), 1);
    assert_eq!(
        ctx.result.errors[0].issue,
        Violation::MissingRequiredKey { key: "name".into() }.into()
    );
    assert_eq!(input, json!({}));
}

/// Check the null boundary for each schema type without duplicating rule algorithms.
fn null_conforms<V: ValidatableValue>(
    schema: SchemaView<'_>,
    input: &V,
    ctx: &mut Context,
    state: &mut ValidationState<'_>,
) -> bool {
    match schema {
        SchemaView::Bool(schema) => matches!(
            conformance::validate_bool(schema, input, ctx, state),
            NodeValidation::Null
        ),
        SchemaView::Int(schema) => matches!(
            conformance::validate_int(schema, input, ctx, state),
            NodeValidation::Null
        ),
        SchemaView::Str(schema) => matches!(
            conformance::validate_str(schema, input, ctx, state),
            NodeValidation::Null
        ),
        SchemaView::List(schema) => matches!(
            conformance::validate_list(schema, input, ctx, state),
            NodeValidation::Null
        ),
        SchemaView::Dict(schema) => matches!(
            conformance::validate_dict(schema, input, ctx, state),
            NodeValidation::Null
        ),
        SchemaView::AvdDesignRoot(_) => panic!("expected field schema"),
    }
}

#[test]
fn required_nulls_are_consistency_and_explicit_null_policy_is_conformance() {
    for (name, expected) in [
        ("bool", Type::Bool),
        ("int", Type::Int),
        ("str", Type::Str),
        ("list", Type::List),
        ("dict", Type::Dict),
    ] {
        let store = store(&json!({"type": name, "required": true}));
        let schema = field(&store);
        for restrict_null_values in [false, true] {
            for relaxed_validation in [false, true] {
                for ignore_required_keys_on_root_dict in [false, true] {
                    let mut ctx = Context::new(Some(&Configuration {
                        ignore_required_keys_on_root_dict,
                        restrict_null_values,
                        ..Default::default()
                    }));
                    let mut state = ValidationState {
                        relaxed_validation,
                        path: vec!["value".into()].into(),
                        ..Default::default()
                    };
                    let input = json!(null);
                    let conforms = null_conforms(schema, &input, &mut ctx, &mut state);
                    assert_eq!(conforms, !restrict_null_values);
                    assert_eq!(ctx.result.errors.len(), usize::from(restrict_null_values));
                    if conforms {
                        let rejected = consistency::validate_required_null(
                            &input,
                            schema.required(),
                            &mut ctx,
                            &state,
                            expected.clone(),
                        );
                        assert_eq!(
                            rejected,
                            !relaxed_validation && !ignore_required_keys_on_root_dict
                        );
                    }
                    for error in &ctx.result.errors {
                        assert_eq!(
                            error.issue,
                            Violation::InvalidType {
                                expected: expected.clone(),
                                found: Type::Null,
                            }
                            .into()
                        );
                    }
                }
            }
        }
    }
}

#[test]
fn list_bounds_are_consistency_even_in_relaxed_mode() {
    for (bounds, input, expected) in [
        (
            json!({"min_length": 2}),
            json!(["one"]),
            Violation::LengthBelowMinimum {
                minimum: 2,
                found: 1,
            },
        ),
        (
            json!({"max_length": 1}),
            json!(["one", "two"]),
            Violation::LengthAboveMaximum {
                maximum: 1,
                found: 2,
            },
        ),
    ] {
        let mut definition = json!({"type": "list", "items": {"type": "str"}});
        definition
            .as_object_mut()
            .unwrap()
            .extend(bounds.as_object().unwrap().clone());
        let store = store(&definition);
        let SchemaView::List(schema) = field(&store) else {
            panic!("expected list")
        };
        for relaxed_validation in [false, true] {
            let mut ctx = Context::new(None);
            let mut state = ValidationState {
                relaxed_validation,
                ..Default::default()
            };
            let NodeValidation::Valid(sequence) =
                conformance::validate_list(schema, &input, &mut ctx, &mut state)
            else {
                panic!("partial list should conform")
            };
            validate_primary_key_uniqueness(schema, &sequence, &mut ctx, &state);
            assert_eq!(ctx.result.errors.as_slice(), []);
            consistency::validate_list(schema, &input, &sequence, &mut ctx, &state);
            assert_eq!(ctx.result.errors.len(), 1);
            assert_eq!(ctx.result.errors[0].issue, expected.clone().into());
        }
    }
}

#[test]
fn primary_key_integrity_is_conformance_despite_requiredness_exemptions() {
    for allow_duplicate_primary_key in [false, true] {
        let store = store(
            &json!({"type": "list", "primary_key": "id", "allow_duplicate_primary_key": allow_duplicate_primary_key,
                "items": {"type": "dict", "keys": {"id": {"type": "str"}, "required": {"type": "str", "required": true}}}
            }),
        );
        let SchemaView::List(schema) = field(&store) else {
            panic!("expected list")
        };
        let mut ctx = Context::new(Some(&Configuration {
            ignore_required_keys_on_root_dict: true,
            ..Default::default()
        }));
        let state = ValidationState {
            relaxed_validation: true,
            ..Default::default()
        };
        for input in [json!({}), json!({"id": null})] {
            conformance::validate_list_item(schema, &input, &mut ctx, &state);
        }
        assert_eq!(ctx.result.errors.len(), 2);
        for error in &ctx.result.errors {
            assert_eq!(
                error.issue,
                Violation::MissingRequiredKey { key: "id".into() }.into()
            );
        }
    }
}

#[test]
fn primary_key_uniqueness_is_shared_and_honors_duplicate_allowed_lists() {
    for (key_type, allow_duplicate_primary_key) in
        [("str", false), ("str", true), ("int", false), ("int", true)]
    {
        let store = store(
            &json!({"type": "list", "primary_key": "id", "allow_duplicate_primary_key": allow_duplicate_primary_key,
                "items": {"type": "dict", "keys": {"id": {"type": key_type}}}
            }),
        );
        let SchemaView::List(schema) = field(&store) else {
            panic!("expected list")
        };
        let input = if key_type == "int" {
            json!([{"id": "010"}, {"id": 10}])
        } else {
            json!([{"id": "same"}, {"id": "same"}])
        };
        let mut ctx = Context::new(None);
        let mut state = ValidationState {
            relaxed_validation: true,
            ..Default::default()
        };
        let NodeValidation::Valid(sequence) =
            conformance::validate_list(schema, &input, &mut ctx, &mut state)
        else {
            panic!("expected list view")
        };
        validate_primary_key_uniqueness(schema, &sequence, &mut ctx, &state);
        assert_eq!(
            ctx.result.errors.len(),
            if allow_duplicate_primary_key { 0 } else { 2 }
        );
        let conformance_errors = std::mem::take(&mut ctx.result.errors);
        consistency::validate_list(schema, &input, &sequence, &mut ctx, &state);
        assert_eq!(ctx.result.errors, conformance_errors);
    }
}

fn nested_uniqueness<V: ValidatableValue>(
    schema: avdschema::ListView<'_>,
    input: &V,
) -> crate::ValidationResult {
    let mut ctx = Context::new(None);
    let mut state = ValidationState::with_path(vec!["value".into()].into());
    let NodeValidation::Valid(sequence) =
        conformance::validate_list(schema, input, &mut ctx, &mut state)
    else {
        panic!("expected list view")
    };
    validate_primary_key_uniqueness(schema, &sequence, &mut ctx, &state);
    assert_eq!(ctx.result.errors.as_slice(), []);
    consistency::validate_list(schema, input, &sequence, &mut ctx, &state);
    assert_eq!(ctx.result.errors.len(), 2);
    assert_eq!(
        ctx.result.errors[0].path.to_string(),
        "value[0].members[0].name"
    );
    assert_eq!(
        ctx.result.errors[1].path.to_string(),
        "value[1].members[0].name"
    );
    for (error, other) in ctx.result.errors.iter().zip(ctx.result.errors.iter().rev()) {
        assert_eq!(
            error.issue,
            Violation::ValueNotUnique {
                other_path: other.path.clone(),
                other_span: other.span.clone(),
                other_source: other.source.clone(),
            }
            .into()
        );
    }
    ctx.result
}

#[test]
fn additional_uniqueness_is_consistency_with_nested_list_paths_and_yaml_locations() {
    let store = store(
        &json!({"type": "list", "primary_key": "id", "allow_duplicate_primary_key": true,
            "unique_keys": ["members.name"], "items": {"type": "dict", "keys": {
                "id": {"type": "str"}, "members": {"type": "list", "items": {"type": "dict", "keys": {"name": {"type": "str"}}}}
            }}
        }),
    );
    let SchemaView::List(schema) = field(&store) else {
        panic!("expected list")
    };
    let input = json!([{"id": "same", "members": [{"name": "duplicate"}]}, {"id": "same", "members": [{"name": "duplicate"}]}]);
    let json_result = nested_uniqueness(schema, &input);
    assert!(json_result.errors.iter().all(|error| error.span.is_none()));
    let (documents, errors) =
        yaml_parser::parse_with_source(&input.to_string(), Some(Arc::from("fragment.yml")));
    assert_eq!(errors.as_slice(), []);
    let yaml_result = nested_uniqueness(schema, &documents[0]);
    for error in yaml_result.errors {
        assert!(error.span.is_some());
        assert_eq!(error.source.as_deref(), Some("fragment.yml"));
    }
}

#[test]
fn lifecycle_is_conformance_and_replacement_coexistence_is_consistency() {
    for warning in [false, true] {
        for removed in [false, true] {
            for allow_with_new_key in [false, true] {
                let store = store(&json!({"type": "str", "deprecation": {
                    "warning": warning, "removed": removed, "allow_with_new_key": allow_with_new_key,
                    "new_key": "replacement or nested.name"
                }}));
                let deprecation = field(&store).deprecation().unwrap();
                let input = json!({"replacement": null, "nested": {"name": "value"}});
                let mapping = input.as_mapping().unwrap();
                for relaxed_validation in [false, true] {
                    let mut ctx = Context::new(None);
                    let state = ValidationState {
                        relaxed_validation,
                        path: vec!["value".into()].into(),
                        ..Default::default()
                    };
                    let flow = conformance::validate_deprecation(
                        deprecation,
                        None,
                        None,
                        &mut ctx,
                        &state,
                    );
                    assert_eq!(flow.is_break(), removed && warning);
                    assert_eq!(ctx.result.errors.len(), usize::from(flow.is_break()));
                    assert_eq!(ctx.result.warnings.len(), usize::from(warning && !removed));
                    ctx.result.errors.clear();
                    consistency::validate_deprecation(
                        deprecation,
                        None,
                        None,
                        &mapping,
                        &mut ctx,
                        &state,
                    );
                    let conflicts = !removed && !allow_with_new_key && !relaxed_validation;
                    assert_eq!(ctx.result.errors.len(), if conflicts { 2 } else { 0 });
                    for error in &ctx.result.errors {
                        assert!(matches!(
                            error.issue,
                            ErrorIssue::Violation(Violation::DeprecatedConflict { .. })
                        ));
                    }
                }
            }
        }
    }
}

#[test]
fn valid_node_and_coerced_output_do_not_prove_diagnostic_success() {
    let store = store(&json!({"type": "str", "min_length": 3}));
    let SchemaView::Str(schema) = field(&store) else {
        panic!("expected string")
    };
    let mut ctx = Context::new(None);
    assert!(matches!(
        conformance::validate_str(schema, &json!(1), &mut ctx, &mut ValidationState::default()),
        NodeValidation::Valid(_)
    ));
    assert_eq!(ctx.result.errors.len(), 1);
    assert_eq!(
        ctx.result.errors[0].issue,
        Violation::LengthBelowMinimum {
            minimum: 3,
            found: 1
        }
        .into()
    );
    let output = store
        .validate_value(
            &json!({"value": 1}),
            SchemaName::CvDeploy,
            Some(&Configuration {
                return_coerced_data: true,
                ..Default::default()
            }),
        )
        .unwrap();
    assert_eq!(output.coerced, Some(json!({"value": "1"})));
    assert_eq!(output.result.errors.len(), 1);
}

fn combined_validation_fixture() -> (Store, Value) {
    let store = store(&json!({"type": "dict", "keys": {
        "items": {"type": "list", "min_length": 3, "primary_key": "id", "unique_keys": ["alias"],
            "items": {"type": "dict", "keys": {"id": {"type": "str"}, "alias": {"type": "str"}, "count": {"type": "int"}}}},
        "old": {"type": "int", "deprecation": {"warning": true, "new_key": "new"}},
        "new": {"type": "str"}, "required": {"type": "str", "required": true},
        "retired": {"type": "dict", "deprecation": {"warning": true, "removed": true}, "keys": {"child": {"type": "int", "required": true}}}
    }}));
    let input = json!({"value": {
        "items": [{"id": "same", "alias": "duplicate", "count": "1"}, {"id": "same", "alias": "duplicate", "count": "bad"}],
        "old": "bad", "new": 42, "retired": {"child": "bad"}
    }});
    (store, input)
}

fn issues_without_sources(result: &crate::ValidationResult) -> Vec<ErrorIssue> {
    result
        .errors
        .iter()
        .map(|error| {
            // JSON lacks locations; clear YAML locations for cross-backend comparison.
            let mut issue = error.issue.clone();
            if let ErrorIssue::Violation(Violation::ValueNotUnique {
                other_span,
                other_source,
                ..
            }) = &mut issue
            {
                *other_span = None;
                *other_source = None;
            }
            issue
        })
        .collect()
}

#[test]
fn combined_validation_preserves_interleaved_diagnostics_and_output_modes() {
    let (store, input) = combined_validation_fixture();
    let mut coerced = input.clone();
    coerced["value"]["items"][0]["count"] = json!(1);
    coerced["value"]["new"] = json!("42");
    let expected_paths = [
        "value.items",
        "value.items[0].alias",
        "value.items[1].alias",
        "value.items[0].id",
        "value.items[1].id",
        "value.items[1].count",
        "value.old",
        "value.old",
        "value.retired",
        "value",
    ];
    let mut baseline = None;
    for return_coerced_data in [false, true] {
        for return_coercion_infos in [false, true] {
            let configuration = Configuration {
                return_coerced_data,
                return_coercion_infos,
                ..Default::default()
            };
            let json = store
                .validate_json(
                    &input.to_string(),
                    SchemaName::CvDeploy,
                    Some(&configuration),
                )
                .unwrap();
            let yaml = store
                .validate_yaml_with_source(
                    &input.to_string(),
                    Some(Arc::from("input.yml")),
                    SchemaName::CvDeploy,
                    Some(&configuration),
                )
                .unwrap();
            assert_eq!(json.input_diagnostics.as_slice(), []);
            assert_eq!(yaml.input_diagnostics.as_slice(), []);
            let json = json.document;
            let yaml = &yaml.documents[0];
            assert_eq!(json.coerced, return_coerced_data.then(|| coerced.clone()));
            assert_eq!(yaml.coerced.is_some(), return_coerced_data);
            if let Some(node) = &yaml.coerced {
                assert_eq!(
                    node.get("value")
                        .unwrap()
                        .get("new")
                        .unwrap()
                        .as_str()
                        .unwrap(),
                    "42"
                );
            }
            for result in [&json.result, &yaml.result] {
                assert_eq!(
                    result
                        .errors
                        .iter()
                        .map(|error| error.path.to_string())
                        .collect::<Vec<_>>(),
                    expected_paths
                );
                assert_eq!(result.warnings.len(), 1);
                assert_eq!(
                    result.infos.len(),
                    if return_coercion_infos { 2 } else { 0 }
                );
                let issues = issues_without_sources(result);
                if let Some(expected) = &baseline {
                    assert_eq!(&issues, expected);
                } else {
                    baseline = Some(issues);
                }
            }
            assert!(
                yaml.result
                    .errors
                    .iter()
                    .all(|error| error.span.is_some()
                        && error.source.as_deref() == Some("input.yml"))
            );
        }
    }
}

/// Use the declared scalar conversion in both passes, including optional string lowercasing.
#[test]
fn string_and_boolean_primary_keys_follow_the_field_schema() {
    for (key_schema, left, right, duplicate) in [
        (json!({"type": "str"}), json!(1), json!("1"), true),
        (json!({"type": "str"}), json!("01"), json!(1), false),
        (json!({"type": "str"}), json!("LEAF"), json!("leaf"), false),
        (
            json!({"type": "str", "convert_to_lower_case": true}),
            json!("LEAF"),
            json!("leaf"),
            true,
        ),
        (json!({"type": "bool"}), json!(true), json!(true), true),
    ] {
        let store = store(&json!({
            "type": "list", "primary_key": "id", "items": {
                "type": "dict", "keys": {"id": key_schema}
            }
        }));
        let input = json!({"value": [{"id": left}, {"id": right}]});
        for result in validation_pass_results(&store, &input) {
            assert_eq!(result.errors.len(), if duplicate { 2 } else { 0 });
            for error in result.errors {
                assert!(matches!(
                    error.issue,
                    ErrorIssue::Violation(Violation::ValueNotUnique { .. })
                ));
            }
        }
    }
}

/// Run the combined entrypoint with and without coercion output, then run conformance alone.
fn validation_pass_results<V: ValidatableValue>(
    store: &Store,
    input: &V,
) -> [crate::ValidationResult; 3] {
    let [diagnostics_only, with_output] = [false, true].map(|return_coerced_data| {
        store
            .validate_value(
                input,
                SchemaName::CvDeploy,
                Some(&Configuration {
                    return_coerced_data,
                    ..Default::default()
                }),
            )
            .unwrap()
            .result
    });
    let schema = store.get(SchemaName::CvDeploy).unwrap();
    let conforming = validate_conformance(store, schema, input, None).result;
    [diagnostics_only, with_output, conforming]
}

/// Detect the same collision in JSON and YAML without depending on a coerced output tree.
#[test]
fn integer_primary_keys_are_compared_after_conversion_in_both_passes() {
    let store = store(&json!({
        "type": "list", "primary_key": "id",
        "items": {"type": "dict", "keys": {"id": {"type": "int"}}}
    }));
    let json = json!({"value": [{"id": "010"}, {"id": 10}, {"id": 11}]});
    let (yaml, errors) = yaml_parser::parse_with_source(
        "value:\n  - id: '010'\n  - id: 10\n  - id: 11\n",
        Some(Arc::from("fragment.yml")),
    );
    assert_eq!(errors.as_slice(), []);
    for (source, results) in [
        (None, validation_pass_results(&store, &json)),
        (
            Some("fragment.yml"),
            validation_pass_results(&store, yaml.first().unwrap()),
        ),
    ] {
        for result in results {
            let [first, second] = result.errors.as_slice() else {
                panic!(
                    "expected duplicate diagnostics for both keys: {:?}",
                    result.errors
                );
            };
            for (error, other) in [(first, second), (second, first)] {
                assert!(matches!(
                    &error.issue,
                    ErrorIssue::Violation(Violation::ValueNotUnique {
                        other_path, other_span, other_source,
                    }) if *other_path == other.path
                        && *other_span == other.span
                        && *other_source == other.source
                ));
                assert_eq!(error.source.as_deref(), source);
                assert_eq!(error.span.is_some(), source.is_some());
            }
            assert_eq!(first.path.to_string(), "value[0].id");
            assert_eq!(second.path.to_string(), "value[1].id");
            if source.is_some() {
                assert_ne!(first.span, second.span);
            }
        }
    }
}

/// An invalid container is neither a scalar key nor a collection of candidate keys.
#[test]
fn invalid_primary_keys_do_not_report_duplicate_errors() {
    for (key_type, expected_type, value) in [
        ("int", Type::Int, json!(1)),
        ("str", Type::Str, json!("leaf")),
        ("bool", Type::Bool, json!(true)),
    ] {
        let store = store(&json!({
            "type": "list", "primary_key": "id",
            "items": {"type": "dict", "keys": {"id": {"type": key_type}}}
        }));
        let input = json!({"value": [{"id": [value]}, {"id": {}}, {"id": {}}, {"id": value}]});
        for result in validation_pass_results(&store, &input) {
            assert_eq!(result.errors.len(), 3);
            for error in result.errors {
                assert!(matches!(
                    error.issue,
                    ErrorIssue::Violation(Violation::InvalidType { expected, .. })
                        if expected == expected_type
                ));
            }
        }
    }
}

#[test]
fn duplicate_mapping_keys_fail_conformance_at_both_source_locations() {
    let store = store(&json!({"type": "dict", "keys": {"name": {"type": "str"}}}));
    let SchemaView::Dict(schema) = field(&store) else {
        panic!("expected dictionary")
    };
    let (documents, errors) = yaml_parser::parse_with_source(
        "name: first\nname: second\n",
        Some(Arc::from("fragment.yml")),
    );
    assert_eq!(errors.as_slice(), []);
    let mut ctx = Context::new(None);
    let outcome = conformance::validate_dict(
        schema,
        &documents[0],
        &mut ctx,
        &mut ValidationState::default(),
    );
    assert!(matches!(outcome, NodeValidation::Valid(_)));
    assert_eq!(ctx.result.errors.len(), 2);
    for error in &ctx.result.errors {
        assert_eq!(error.issue, Violation::DuplicateKey().into());
        assert_eq!(error.path.to_string(), "name");
        assert_eq!(error.source.as_deref(), Some("fragment.yml"));
        assert!(error.span.is_some());
    }
    assert_ne!(ctx.result.errors[0].span, ctx.result.errors[1].span);
}
