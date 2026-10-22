// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Resolved root sources remain usable without retaining the source document.

use crate::{StoreValidate as _, StoreValidateInput as _};
use avdschema::{DynamicKeySource, SchemaView, Store};
use serde_json::json;

fn store() -> Store {
    Store::from_json(&json!({"test": {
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
    }), "test", None).unwrap();
    assert!(
        output.result.errors.is_empty(),
        "{:?}",
        output.result.errors
    );
    assert!(output.coerced.is_none());
    let resolved = output.result.resolved_dynamic_keys;
    for key in ["nodes", "_private_nodes", "absent"] {
        assert_eq!(resolved[key].source, DynamicKeySource::NodeTypes);
    }
    assert_eq!(resolved["shared"].source, DynamicKeySource::CustomNodeTypes);
    assert_eq!(resolved.len(), 4);
    let target = store.schema(resolved["nodes"].schema_id).unwrap();
    assert!(matches!(target, SchemaView::List(_)));
    assert_eq!(target.id(), resolved["nodes"].schema_id);
    let list = store
        .get_schema_info("test", &["nodes".into()], Some(&resolved))
        .unwrap()
        .unwrap();
    assert_eq!(list.schema_type, "list");
    assert_eq!(list.primary_key, Some("name"));
    let leaf = store
        .get_schema_info(
            "test",
            &["nodes".into(), "0".into(), "name".into()],
            Some(&resolved),
        )
        .unwrap()
        .unwrap();
    assert_eq!(leaf.schema_type, "str");
    assert_eq!(
        store
            .get_schema_info("test", &["shared".into()], Some(&resolved))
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
            "test",
            None,
        )
        .unwrap();
    assert!(output.input_diagnostics.is_empty());
    assert_eq!(output.documents.len(), 2);
    for (document, name) in output.documents.iter().zip(["one", "two"]) {
        assert!(document.result.errors.is_empty());
        assert_eq!(document.result.resolved_dynamic_keys.len(), 1);
        assert_eq!(
            document.result.resolved_dynamic_keys[name].source,
            DynamicKeySource::NodeTypes
        );
    }
}

#[test]
fn unsupported_sources_produce_a_schema_error_instead_of_partial_metadata() {
    let store = Store::from_json(
        r#"{"test":{"type":"dict","dynamic_keys":{"node_type_keys.key":{"type":"str"},"unsupported":{"type":"str"}}}}"#,
    )
    .unwrap();
    let output = store
        .validate_value(
            &json!({"node_type_keys": [{"key": "selected"}]}),
            "test",
            None,
        )
        .unwrap();
    assert_eq!(output.result.errors.len(), 1);
    assert!(output.result.resolved_dynamic_keys.is_empty());
    assert!(
        matches!(&output.result.errors[0].issue, crate::feedback::ErrorIssue::InternalError { message } if message.contains("unsupported"))
    );
}
