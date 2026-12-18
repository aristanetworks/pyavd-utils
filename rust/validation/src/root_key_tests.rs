// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Root schema selections remain usable without retaining the input document.

use avdschema::AvdDesignRootView;
use avdschema::DynamicKeySource;
use avdschema::SchemaName;
use avdschema::SchemaView;
use avdschema::Store;
use serde_json::json;

use crate::Configuration;
use crate::StoreValidate as _;
use crate::StoreValidateInput as _;
use crate::validate_conformance;

fn store() -> Store {
    Store::from_json(&json!({"eos_config": {"type": "dict"}, "avd_design": {
        "type": "dict",
        "keys": {
            "node_type_keys": {"type": "list",
                "items": {"type": "dict", "keys": {"key": {"type": "str"}}}},
            "custom_node_type_keys": {"type": "list",
                "items": {"type": "dict", "keys": {"key": {"type": "str"}}}},
            "connected_endpoints_keys": {"type": "list",
                "items": {"type": "dict", "keys": {"key": {"type": "str"}}}},
            "fixed": {"type": "str"},
            "nested": {"type": "dict", "keys": {"local": {"type": "bool"}}}
        },
        "dynamic_keys": {
            "node_type_keys.key": {"type": "list", "primary_key": "name", "items": {
                "type": "dict", "keys": {"name": {"type": "str"}}
            }},
            "custom_node_type_keys.key": {"type": "int"},
            "connected_endpoints_keys.key": {"type": "str", "deprecation": {"warning": false, "removed": true}}
        }
    }}).to_string()).unwrap()
}

#[test]
fn selections_preserve_precedence_and_enable_lookup_without_input() {
    let store = store();
    let output = store.validate_value(&json!({
        "node_type_keys": [{"key": "nodes"}, {"key": "shared"}, {"key": "fixed"}, {"key": "_private_nodes"}, {"key": "absent"}],
        "custom_node_type_keys": [{"key": "shared"}],
        "connected_endpoints_keys": [{"key": "removed"}],
        "nodes": [{"name": "leaf"}], "shared": "42", "fixed": "static",
        "_private_nodes": null, "nested": {"local": true}
    }), SchemaName::AvdDesign, None).unwrap();
    assert!(
        output.result.errors.is_empty(),
        "{:?}",
        output.result.errors
    );
    assert!(output.coerced.is_none());
    let resolved = output.result.resolved_root_keys;
    assert_eq!(resolved.len(), 3);
    assert!(!resolved.contains_key("absent"));
    assert!(!resolved.contains_key("fixed"));
    assert_eq!(resolved["nodes"], resolved["_private_nodes"]);
    let list = store
        .get_schema_info(SchemaName::AvdDesign, &["nodes".into()], Some(&resolved))
        .unwrap()
        .unwrap();
    assert_eq!(list.schema_type, "list");
    assert_eq!(list.primary_key, Some("name"));
    let leaf = store
        .get_schema_info(
            SchemaName::AvdDesign,
            &["nodes".into(), "0".into(), "name".into()],
            Some(&resolved),
        )
        .unwrap()
        .unwrap();
    assert_eq!(leaf.schema_type, "str");
    assert_eq!(
        store
            .get_schema_info(SchemaName::AvdDesign, &["shared".into()], Some(&resolved))
            .unwrap()
            .unwrap()
            .schema_type,
        "int"
    );
}

#[test]
fn yaml_documents_have_independent_root_maps() {
    let store = store();
    let output = store
        .validate_yaml(
            "node_type_keys: [{key: one}]\none: []\n---\nnode_type_keys: [{key: two}]\ntwo: []\n",
            SchemaName::AvdDesign,
            None,
        )
        .unwrap();
    assert_eq!(output.input_diagnostics.as_slice(), []);
    assert_eq!(output.documents.len(), 2);
    for (document, name) in output.documents.iter().zip(["one", "two"]) {
        assert_eq!(document.result.errors.as_slice(), []);
        assert_eq!(document.result.resolved_root_keys.len(), 1);
        assert!(matches!(
            store
                .get_schema_from_path_with_resolved_keys(
                    SchemaName::AvdDesign,
                    &[name.into()],
                    &document.result.resolved_root_keys,
                )
                .unwrap(),
            Some(SchemaView::List(_))
        ));
    }
}

#[test]
fn every_dynamic_source_retains_usable_schema_ids_with_and_without_coercion() {
    let cases = [
        (
            DynamicKeySource::NodeTypes,
            "my_nodes",
            json!({"type": "bool"}),
            json!(true),
        ),
        (
            DynamicKeySource::CustomNodeTypes,
            "custom_nodes",
            json!({"type": "int"}),
            json!(42),
        ),
        (
            DynamicKeySource::ConnectedEndpoints,
            "my_devices",
            json!({"type": "str"}),
            json!("device"),
        ),
        (
            DynamicKeySource::CustomConnectedEndpoints,
            "custom_devices",
            json!({"type": "dict", "keys": {"label": {"type": "str"}}}),
            json!({"label": "device"}),
        ),
        (
            DynamicKeySource::NetworkServices,
            "corporate",
            json!({"type": "list", "primary_key": "name", "items": {"type": "dict", "keys": {"name": {"type": "str"}}}}),
            json!([{"name": "tenant"}]),
        ),
    ];
    let mut schema = json!({"type": "dict", "keys": {}, "dynamic_keys": {}});
    let mut input = json!({});
    for (source, key, target, value) in &cases {
        let [declaration, field] = source.components();
        schema["keys"][declaration] = json!({
            "type": "list", "items": {"type": "dict", "keys": {(field): {"type": "str"}}}
        });
        schema["dynamic_keys"][source.path()] = target.clone();
        input[declaration] = json!([{(field): *key}]);
        input[*key] = value.clone();
    }
    let store = Store::from_json(
        &json!({"eos_config": {"type": "dict"}, "avd_design": schema}).to_string(),
    )
    .unwrap();
    for return_coerced_data in [false, true] {
        let configuration = Configuration {
            return_coerced_data,
            ..Default::default()
        };
        let output = store
            .validate_value(&input, SchemaName::AvdDesign, Some(&configuration))
            .unwrap();
        assert_eq!(output.result.errors.as_slice(), []);
        assert_eq!(output.coerced.is_some(), return_coerced_data);
        let resolved = output.result.resolved_root_keys;
        assert_eq!(resolved.len(), cases.len());
        for (_, key, target, _) in &cases {
            let info = store
                .get_schema_info(SchemaName::AvdDesign, &[(*key).to_owned()], Some(&resolved))
                .unwrap()
                .unwrap();
            assert_eq!(info.schema_type, target["type"].as_str().unwrap());
            assert_eq!(
                info.primary_key,
                target
                    .get("primary_key")
                    .and_then(serde_json::Value::as_str)
            );
        }
    }
}

#[test]
fn unknown_root_keys_are_not_recorded_as_schema_selections() {
    for allow_other_keys in [false, true] {
        let store = Store::from_json(
            &json!({"eos_config": {"type": "dict", "allow_other_keys": allow_other_keys}, "avd_design": {
                "type": "dict",
                "allow_other_keys": allow_other_keys,
                "keys": {
                    "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}, "default": ["custom_"]},
                    "node_type_keys": {
                    "type": "list", "default": [{"key": "absent"}],
                    "items": {"type": "dict", "keys": {"key": {"type": "str"}}}
                }},
                "dynamic_keys": {"node_type_keys.key": {"type": "str"}}
            }})
            .to_string(),
        )
        .unwrap();
        let output = store
            .validate_value(
                &json!({
                    "unknown": true,
                    "custom_structured_configuration_router_bgp": {"as": 65000}
                }),
                SchemaName::AvdDesign,
                None,
            )
            .unwrap();
        assert_eq!(
            output.result.errors.len(),
            if allow_other_keys { 0 } else { 2 }
        );
        let resolved = output.result.resolved_root_keys;
        assert!(resolved.is_empty());
        assert!(
            store
                .get_schema_info(SchemaName::AvdDesign, &["absent".into()], Some(&resolved))
                .unwrap()
                .is_none()
        );
    }
}

#[test]
fn custom_root_underscore_keys_are_independent_of_unknown_key_policy() {
    for (allow_other_keys, prevent_unknown_custom_structured_config_keys) in
        [(false, false), (false, true), (true, false), (true, true)]
    {
        let configuration = Configuration {
            return_coerced_data: true,
            prevent_unknown_custom_structured_config_keys,
            ..Default::default()
        };
        let store = Store::from_json(&json!({
            "avd_design": {"type": "dict", "allow_other_keys": true, "keys": {
                "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}}
            }},
            "eos_config": {"type": "dict", "allow_other_keys": allow_other_keys, "keys": {
                "number": {"type": "int"}, "_declared": {"type": "int"}
            }}
        }).to_string()).unwrap();
        for (prefixes, prefix) in [
            (json!(["custom_"]), "custom_"),
            (json!([""]), ""),
            (json!(["_custom_"]), "_custom_"),
            (json!(["custom", "custom_"]), "custom_"),
        ] {
            let number = format!("{prefix}number");
            let declared = format!("{prefix}_declared");
            let unknown = format!("{}unknown", prefixes[0].as_str().unwrap());
            let input = json!({
                "custom_structured_configuration_prefix": prefixes,
                (number.clone()): "42", (declared.clone()): "43",
                (unknown.clone()): true, (format!("{prefix}_comment")): "kept",
                "_private": {"value": true}
            });
            let mut expected = input.clone();
            expected[&number] = json!(42);
            expected[&declared] = json!(43);
            let json_output = store
                .validate_value(&input, SchemaName::AvdDesign, Some(&configuration))
                .unwrap();
            assert_eq!(json_output.coerced, Some(expected));
            let yaml_output = store
                .validate_yaml(
                    &input.to_string(),
                    SchemaName::AvdDesign,
                    Some(&configuration),
                )
                .unwrap();
            assert_eq!(yaml_output.input_diagnostics.as_slice(), []);
            let yaml_result = yaml_output.documents.into_iter().next().unwrap().result;
            for result in [json_output.result, yaml_result] {
                let rejects_unknown = (!allow_other_keys
                    || prevent_unknown_custom_structured_config_keys)
                    && !unknown.starts_with('_');
                assert_eq!(result.errors.len(), usize::from(rejects_unknown));
                if rejects_unknown {
                    assert_eq!(result.errors[0].path, vec![unknown.clone()].into());
                    assert_eq!(
                        result.errors[0].issue,
                        crate::feedback::Violation::UnexpectedKey().into()
                    );
                }
                assert_eq!(result.resolved_root_keys.len(), 2);
                for key in [&number, &declared] {
                    assert!(result.resolved_root_keys.contains_key(key));
                }
            }
        }
    }
}

#[test]
fn unsupported_sources_are_rejected_when_loading_schema() {
    let error = Store::from_json(
        r#"{"avd_design":{"type":"dict","dynamic_keys":{"node_type_keys.key":{"type":"str"},"unsupported":{"type":"str"}}}}"#,
    )
    .unwrap_err();
    assert!(error.to_string().contains("unsupported"));
}

/// Verify prefix lookup from a conformance projection that has no custom payloads.
fn check_lookup_from_selector_projection(
    store: &Store,
    root: AvdDesignRootView<'_>,
    input: &serde_json::Value,
    expected: &[&str],
) {
    let projection = validate_conformance(
        store,
        SchemaView::Dict(root.selector_dict()),
        input,
        Some(&Configuration {
            omit_unknown_keys_on_root_dict: true,
            ..Default::default()
        }),
    );
    assert_eq!(projection.result.errors.as_slice(), []);
    let selectors = projection.coerced.unwrap();
    let resolver = root.root_key_resolver(selectors.as_object().unwrap(), None);
    assert_eq!(
        resolver.get("custom_interfaces").is_some(),
        expected.contains(&"custom_interfaces")
    );
    for key in expected {
        assert!(selectors.get(key).is_none());
        assert!(matches!(
            resolver.get(key),
            Some(avdschema::KeyResolution::CustomSchema { .. })
        ));
    }
}

#[test]
fn custom_root_selections_retain_schema_ids_and_enable_lookup_without_input() {
    let store = Store::from_json(r#"{
        "avd_design": {"type": "dict", "allow_other_keys": true, "keys": {
            "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}, "default": ["custom_", "custom_long_"]},
            "custom_static": {"type": "bool"},
            "network_services_keys": {"type": "list", "items": {"type": "dict", "keys": {"name": {"type": "str"}}}}
        }, "dynamic_keys": {"network_services_keys.name": {"type": "str"}}},
        "eos_config": {"type": "dict", "allow_other_keys": true, "keys": {
            "interfaces": {"type": "list", "primary_key": "name", "items": {"type": "dict", "keys": {"name": {"type": "str"}}}},
            "static": {"type": "int"}, "dynamic": {"type": "int"}
        }}
    }"#).unwrap();
    let schema = store.get(SchemaName::AvdDesign).unwrap();
    let SchemaView::AvdDesignRoot(root) = schema else {
        panic!("AVD Design root");
    };
    for (input, expected) in [
        (
            json!({"custom_static": true, "custom_interfaces": [{"name": "Ethernet1"}], "custom_long_interfaces": null,
            "custom_unknown": 1, "network_services_keys": [{"name": "custom_dynamic"}], "custom_dynamic": "label"}),
            vec!["custom_interfaces", "custom_long_interfaces"],
        ),
        (
            json!({"custom_structured_configuration_prefix": [123], "123interfaces": []}),
            vec!["123interfaces"],
        ),
        (
            json!({"custom_structured_configuration_prefix": ["pré_"], "pré_interfaces": []}),
            vec!["pré_interfaces"],
        ),
        (
            json!({"custom_structured_configuration_prefix": [], "custom_interfaces": []}),
            vec![],
        ),
    ] {
        check_lookup_from_selector_projection(&store, root, &input, &expected);
        let json_result = store
            .validate_value(&input, SchemaName::AvdDesign, None)
            .unwrap()
            .result;
        let (documents, errors) = yaml_parser::parse(&input.to_string());
        assert_eq!(errors.as_slice(), []);
        let yaml_result = store
            .validate_value(&documents[0], SchemaName::AvdDesign, None)
            .unwrap()
            .result;
        let json_conformance = validate_conformance(&store, schema, &input, None).result;
        let yaml_conformance = validate_conformance(&store, schema, &documents[0], None).result;
        drop(documents);
        let expects_dynamic = input.get("custom_dynamic").is_some();
        drop(input);
        for result in [json_result, yaml_result, json_conformance, yaml_conformance] {
            assert!(result.errors.is_empty(), "{:?}", result.errors);
            let resolved = result.resolved_root_keys;
            assert_eq!(
                resolved.len(),
                expected.len() + usize::from(expects_dynamic)
            );
            assert!(!resolved.contains_key("custom_static"));
            assert!(!resolved.contains_key("custom_unknown"));
            assert_eq!(resolved.contains_key("custom_dynamic"), expects_dynamic);
            if expects_dynamic {
                assert!(matches!(
                    store
                        .get_schema_from_path_with_resolved_keys(
                            SchemaName::AvdDesign,
                            &["custom_dynamic".into()],
                            &resolved,
                        )
                        .unwrap(),
                    Some(SchemaView::Str(_))
                ));
            }
            for key in &expected {
                let info = store
                    .get_schema_info(SchemaName::AvdDesign, &[(*key).into()], Some(&resolved))
                    .unwrap()
                    .unwrap();
                assert_eq!(info.primary_key, Some("name"));
                let item_info = store
                    .get_schema_info(
                        SchemaName::AvdDesign,
                        &[(*key).into(), "0".into(), "name".into()],
                        Some(&resolved),
                    )
                    .unwrap()
                    .unwrap();
                assert_eq!(item_info.schema_type, "str");
            }
        }
    }
}
