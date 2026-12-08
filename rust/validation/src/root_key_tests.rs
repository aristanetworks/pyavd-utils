// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Resolved root sources remain usable without retaining the source document.

use avdschema::DynamicKeySource;
use avdschema::RootKeySource;
use avdschema::SchemaName;
use avdschema::SchemaView;
use avdschema::Store;
use serde_json::json;

use crate::Configuration;
use crate::StoreValidate as _;
use crate::StoreValidateInput as _;

fn store() -> Store {
    Store::from_json(&json!({"avd_design": {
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
    for key in ["nodes", "_private_nodes", "absent"] {
        assert_eq!(
            resolved[key].source,
            RootKeySource::Dynamic {
                dynamic_key_source: DynamicKeySource::NodeTypes
            }
        );
    }
    assert_eq!(
        resolved["shared"].source,
        RootKeySource::Dynamic {
            dynamic_key_source: DynamicKeySource::CustomNodeTypes
        }
    );
    assert_eq!(resolved.len(), 4);
    let target = store.schema(resolved["nodes"].schema_id).unwrap();
    assert!(matches!(target, SchemaView::List(_)));
    assert_eq!(target.id(), resolved["nodes"].schema_id);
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
        assert_eq!(
            document.result.resolved_root_keys[name].source,
            RootKeySource::Dynamic {
                dynamic_key_source: DynamicKeySource::NodeTypes
            }
        );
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
    let store = Store::from_json(&json!({"avd_design": schema}).to_string()).unwrap();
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
        for (source, key, target, _) in &cases {
            assert_eq!(
                resolved[*key].source,
                RootKeySource::Dynamic {
                    dynamic_key_source: *source
                }
            );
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
            &json!({"avd_design": {
                "type": "dict",
                "allow_other_keys": allow_other_keys,
                "keys": {"node_type_keys": {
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
        assert_eq!(resolved.len(), 1);
        assert_eq!(
            resolved["absent"].source,
            RootKeySource::Dynamic {
                dynamic_key_source: DynamicKeySource::NodeTypes
            }
        );
        assert_eq!(
            store
                .get_schema_info(SchemaName::AvdDesign, &["absent".into()], Some(&resolved))
                .unwrap()
                .unwrap()
                .schema_type,
            "str"
        );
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
