// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

#![allow(
    clippy::unwrap_used,
    clippy::indexing_slicing,
    clippy::panic,
    reason = "Tests inspect known fixture graphs and parsed trees directly"
)]

use avdschema::SchemaName;
use avdschema::Store;
use schema_merge::ListMerge;
use schema_merge::MergeMode;
use schema_merge::MergedValue;
use schema_merge::SameKeyStrategy;
use serde_json::json;
use validation::ValidatableSequence as _;
use validation::ValidatableValue as _;

use super::*;

fn yaml(text: &str, source: &str, devices: &[&str]) -> YamlFragment {
    YamlFragment {
        yaml: text.to_owned(),
        source: source.into(),
        devices: devices.iter().map(|name| (*name).to_owned()).collect(),
        merge: MergeOptions::default(),
    }
}

fn json_fragment(text: &str, devices: &[&str]) -> JsonFragment {
    JsonFragment {
        json: text.to_owned(),
        source: "json-fixture".into(),
        devices: devices.iter().map(|name| (*name).to_owned()).collect(),
        merge: MergeOptions::default(),
    }
}

fn store() -> Store {
    Store::from_json(
        &json!({"cv_deploy": {"type": "dict", "keys": {
            "shared": {"type": "dict", "allow_other_keys": true},
            "only": {"type": "int"},
            "mtu": {"type": "int"},
            "invalid": {"type": "int"},
            "items": {"type": "list", "primary_key": "name", "items": {
                "type": "dict", "allow_other_keys": true, "keys": {"name": {"type": "str"}}
            }}
        }}})
        .to_string(),
    )
    .unwrap()
}

#[test]
fn yaml_inventory_retains_borrowed_nodes_with_compacted_collections() {
    let text = "name: leaf1";
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml(text, "base", &["leaf1"]))
        .unwrap();
    let inputs = inventory.seal();
    let root = YamlFragment::root(&inputs.fragments[0].value).unwrap();

    let default = yaml_parser::ParsedYaml::parse(text.to_owned());
    let yaml_parser::Value::Mapping(default_pairs) = &default.documents()[0].value else {
        panic!("expected a mapping");
    };
    let yaml_parser::Value::Mapping(pairs) = &root.value else {
        panic!("expected a mapping");
    };
    assert_eq!(pairs.len(), 1);
    assert!(pairs.capacity() < default_pairs.capacity());
    assert!(matches!(
        &pairs[0].value.value,
        yaml_parser::Value::String(std::borrow::Cow::Borrowed("leaf1"))
    ));
}

#[test]
fn graph_is_built_during_insertion_and_groups_devices_by_their_current_head() {
    let mut inventory = Inventory::<YamlFragment>::new();
    let general = inventory
        .add_fragment(yaml("{}", "same-source", &["a", "b", "c"]))
        .unwrap();
    let site = inventory
        .add_fragment(yaml("{}", "same-source", &["a", "b", "b"]))
        .unwrap();
    let specific = inventory
        .add_fragment(yaml("{}", "same-source", &["a"]))
        .unwrap();
    let common = inventory
        .add_fragment(yaml("{}", "same-source", &["a", "b", "c", "b"]))
        .unwrap();
    assert_ne!(general, site);
    let inputs = inventory.seal();
    assert_eq!(inputs.fragments.len(), 4);
    assert_eq!(inputs.graph.steps.len(), 6);
    assert_eq!(inputs.graph.devices.len(), 3);
    for (device, previous) in [("a", specific), ("b", site), ("c", general)] {
        let head = inputs.graph.devices[device];
        let step = &inputs.graph.steps[head];
        assert_eq!(step.fragment, common);
        assert_eq!(inputs.graph.steps[step.parent.unwrap()].fragment, previous);
    }
}

#[test]
fn shared_execution_matches_independent_device_merges_in_both_formats() {
    let store = store();
    let fragments = [
        json!({"shared": {"base": 1}, "items": [{"name": "a", "old": 1}]}),
        json!({"shared": {"site": 2}, "items": [{"name": "a", "site": 2}]}),
        json!({"only": 3, "items": [{"name": "b"}]}),
        json!({"shared": {"last": 4}, "items": [{"name": "a", "last": 4}]}),
    ];
    let membership = [
        &["a", "b", "c"][..],
        &["a", "b"],
        &["a"],
        &["a", "b", "c", "a", "late"],
    ];
    for (mode, list_merge) in [
        (MergeMode::Deep, ListMerge::Append),
        (MergeMode::Deep, ListMerge::Replace),
        (MergeMode::Deep, ListMerge::AppendUnique),
        (MergeMode::Shallow, ListMerge::Append),
    ] {
        let options = ValidationOptions::new(SchemaName::CvDeploy);
        let merge = MergeOptions {
            mode,
            list_merge,
            ..MergeOptions::default()
        };
        let mut json_inventory = Inventory::<JsonFragment>::new();
        let mut yaml_inventory = Inventory::<YamlFragment>::new();
        for (value, devices) in fragments.iter().zip(membership) {
            let text = value.to_string();
            let mut json_input = json_fragment(&text, devices);
            json_input.merge = merge;
            let mut yaml_input = yaml(&text, "fixture", devices);
            yaml_input.merge = merge;
            json_inventory.add_fragment(json_input).unwrap();
            yaml_inventory.add_fragment(yaml_input).unwrap();
        }
        let json_inputs = json_inventory.seal();
        let yaml_inputs = yaml_inventory.seal();
        let json_merged = json_inputs.merge(&store, &options).unwrap();
        let yaml_merged = yaml_inputs.merge(&store, &options).unwrap();
        let schema = schema_merge::StoreSchema::new(&store, SchemaName::CvDeploy).unwrap();
        for device in ["a", "b", "c", "late"] {
            let mut values = fragments
                .iter()
                .zip(membership)
                .filter(|(_, devices)| devices.contains(&device))
                .map(|(value, _)| value.clone());
            let expected =
                schema_merge::merge(values.next().unwrap(), values, &schema, merge).unwrap();
            let json_head = json_merged.devices[device];
            let yaml_head = yaml_merged.devices[device];
            assert_eq!(
                json_merged.roots[&json_head].identity(),
                expected.identity()
            );
            assert_eq!(
                yaml_merged.roots[&yaml_head].identity(),
                expected.identity()
            );
        }
    }
}

#[test]
fn shared_terminal_roots_and_shared_subtrees_survive_forks() {
    let store = store();
    let options = ValidationOptions::new(SchemaName::CvDeploy);
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml("shared: {base: 1}", "general", &["a", "b", "c"]))
        .unwrap();
    inventory
        .add_fragment(yaml("shared: {site: 2}", "site", &["a", "b", "c"]))
        .unwrap();
    inventory
        .add_fragment(yaml("only: 3", "specific", &["a"]))
        .unwrap();
    let inputs = inventory.seal();
    let merged = inputs.merge(&store, &options).unwrap();
    assert_eq!(merged.roots.len(), 2);
    assert_eq!(merged.devices["b"], merged.devices["c"]);
    let specific = &merged.roots[&merged.devices["a"]];
    let general = &merged.roots[&merged.devices["b"]];
    assert_eq!(specific.get("only").unwrap().as_i64(), Some(3));
    assert!(general.get("only").is_none());
    let specific_shared = specific.get("shared").unwrap();
    let general_shared = general.get("shared").unwrap();
    let Some(schema_merge::MergedMapping::Expanded(specific_entries)) =
        specific_shared.as_mapping()
    else {
        panic!("expected merged shared mapping")
    };
    let Some(schema_merge::MergedMapping::Expanded(general_entries)) = general_shared.as_mapping()
    else {
        panic!("expected merged shared mapping")
    };
    assert!(std::ptr::eq(specific_entries, general_entries));
    let validated = merged.validate(&store, &options).unwrap();
    assert_eq!(validated.roots.len(), 2);
    assert_eq!(validated.devices["b"], validated.devices["c"]);
}

#[test]
fn validation_returns_original_source_spans_and_owns_feedback_after_inputs_are_dropped() {
    let store = store();
    let mut options = ValidationOptions::new(SchemaName::CvDeploy);
    options.validation.return_coercion_infos = true;
    assert!(!options.validation.return_coerced_data);
    let text = "mtu: '1500'\ninvalid: nope\n";
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml(text, "base", &["a", "b"]))
        .unwrap();
    inventory
        .add_fragment(yaml("mtu: '1600'\n", "specific", &["a"]))
        .unwrap();
    let output = inventory.merge_and_validate(&store, &options).unwrap();
    assert!(output.has_errors());
    for device in ["a", "b"] {
        let result = &output.devices[device];
        assert!(result.validated_data.is_none());
        assert_eq!(result.validation.errors.len(), 1);
        assert_eq!(result.validation.infos.len(), 1);
        let error = &result.validation.errors[0];
        assert_eq!(error.source.as_deref(), Some("base"));
        assert_eq!(
            error.span,
            Some(validation::feedback::SourceSpan { start: 21, end: 25 })
        );
        assert_eq!(Vec::<String>::from(error.path.clone()), ["invalid"]);
    }
    assert_eq!(
        output.devices["a"].validation.infos[0].source.as_deref(),
        Some("specific")
    );
    assert_eq!(
        output.devices["b"].validation.infos[0].source.as_deref(),
        Some("base")
    );
}

#[test]
fn rejected_fragments_do_not_modify_inventory() {
    let mut inventory = Inventory::<YamlFragment>::new();
    let first = inventory
        .add_fragment(yaml("mtu: 1500", "base", &["a"]))
        .unwrap();
    for text in ["", "[", "[]", "null", "---\nmtu: 1\n---\nmtu: 2\n"] {
        let error = inventory
            .add_fragment(yaml(text, "rejected", &["b"]))
            .unwrap_err();
        assert_eq!(error.source.as_ref(), "rejected");
    }
    let second = inventory
        .add_fragment(yaml("only: 1", "next", &["a"]))
        .unwrap();
    assert_ne!(first, second);
    let inputs = inventory.seal();
    assert_eq!(inputs.fragments.len(), 2);
    assert!(!inputs.graph.devices.contains_key("b"));
    let store = store();
    let merged = inputs
        .merge(&store, &ValidationOptions::new(SchemaName::CvDeploy))
        .unwrap();
    let root = &merged.roots[&merged.devices["a"]];
    assert_eq!(root.get("mtu").unwrap().as_i64(), Some(1500));
    assert_eq!(root.get("only").unwrap().as_i64(), Some(1));
}

#[test]
fn json_errors_and_nonobject_roots_are_rejected_with_the_source() {
    let mut inventory = Inventory::<JsonFragment>::new();
    let malformed = inventory
        .add_fragment(json_fragment("{", &["a"]))
        .unwrap_err();
    assert_eq!(malformed.source.as_ref(), "json-fixture");
    assert!(matches!(malformed.kind, FragmentErrorKind::Json(_)));
    let nonobject = inventory
        .add_fragment(json_fragment("[]", &["a"]))
        .unwrap_err();
    assert!(matches!(nonobject.kind, FragmentErrorKind::RootNotMapping));
    let inputs = inventory.seal();
    assert!(inputs.fragments.is_empty());
    assert!(inputs.graph.devices.is_empty());
}

#[test]
fn empty_device_lists_apply_nowhere_and_empty_inventories_can_validate() {
    let store = store();
    let options = ValidationOptions::new(SchemaName::CvDeploy);
    Inventory::<YamlFragment>::new()
        .merge_and_validate(&store, &options)
        .unwrap();
    let mut inventory = Inventory::<JsonFragment>::new();
    inventory
        .add_fragment(json_fragment("{\"mtu\":1500}", &[]))
        .unwrap();
    let inputs = inventory.seal();
    let merged = inputs.merge(&store, &options).unwrap();
    assert!(merged.roots.is_empty());
    assert!(merged.devices.is_empty());
}

#[test]
fn execution_errors_identify_missing_schemas_and_conflicting_fragments() {
    let store = store();
    let schema_error = Inventory::<JsonFragment>::new()
        .merge_and_validate(&store, &ValidationOptions::new(SchemaName::EosConfig))
        .unwrap_err();
    assert!(matches!(schema_error, ValidationError::Schema(_)));
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml("mtu: 1500", "base", &["a"]))
        .unwrap();
    let mut conflicting = yaml("mtu: 1600", "conflict", &["a"]);
    conflicting.merge.same_key_strategy = SameKeyStrategy::MustMatch;
    inventory.add_fragment(conflicting).unwrap();
    let options = ValidationOptions::new(SchemaName::CvDeploy);
    let error = inventory.merge_and_validate(&store, &options).unwrap_err();
    assert!(
        matches!(error, ValidationError::Merge { source, error: schema_merge::MergeError::Conflict { path } } if source.as_ref() == "conflict" && path == ["mtu"])
    );
}

#[test]
fn any_device_input_error_gates_the_common_build() {
    let store = store();
    let mut inventory = Inventory::<JsonFragment>::new();
    inventory
        .add_fragment(json_fragment(
            "{\"mtu\":\"1500\",\"invalid\":\"nope\"}",
            &["a", "b"],
        ))
        .unwrap();
    inventory
        .add_fragment(json_fragment("{\"mtu\":\"1600\"}", &["c"]))
        .unwrap();
    let output = inventory
        .merge_and_validate(&store, &ValidationOptions::new(SchemaName::CvDeploy))
        .unwrap();
    assert!(output.has_errors());
    assert!(output.devices["a"].validated_data.is_none());
    assert!(Arc::ptr_eq(&output.devices["a"], &output.devices["b"]));
    assert_eq!(
        output.devices["c"].validated_data.as_deref(),
        Some(r#"{"mtu":1600}"#)
    );
}

#[test]
fn each_fragment_controls_merge_behavior_without_affecting_other_devices() {
    let store = store();
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml(
            "shared: {base: 1}\nitems: [{name: a, base: 1}]",
            "base",
            &["a", "b"],
        ))
        .unwrap();
    let mut site = yaml(
        "shared: {site: 2}\nitems: [{name: a, site: 2}, {name: b}]",
        "site",
        &["a", "b"],
    );
    site.merge.list_merge = ListMerge::AppendUnique;
    inventory.add_fragment(site).unwrap();
    let mut replace = yaml("items: [{name: c}]", "replace", &["a"]);
    replace.merge.list_merge = ListMerge::Replace;
    inventory.add_fragment(replace).unwrap();
    let mut shallow = yaml("shared: {last: 3}", "shallow", &["a"]);
    shallow.merge.mode = MergeMode::Shallow;
    inventory.add_fragment(shallow).unwrap();
    let output = inventory
        .merge_and_validate(&store, &ValidationOptions::new(SchemaName::CvDeploy))
        .unwrap();
    assert!(!output.has_errors());
    for (device, expected) in [
        (
            "a",
            json!({"shared": {"last": 3}, "items": [{"name": "c"}]}),
        ),
        (
            "b",
            json!({"shared": {"base": 1, "site": 2}, "items": [{"name": "a", "base": 1, "site": 2}, {"name": "b"}]}),
        ),
    ] {
        let actual: serde_json::Value =
            serde_json::from_str(output.devices[device].validated_data.as_ref().unwrap()).unwrap();
        assert_eq!(actual, expected);
    }
}

#[test]
fn parallel_and_serial_validation_return_identical_ordered_json_and_diagnostics() {
    let store = store();
    let validate = |workers| {
        let mut inventory = Inventory::<YamlFragment>::new();
        inventory
            .add_fragment(yaml("mtu: '1500'", "base", &["a", "b", "c", "d"]))
            .unwrap();
        inventory
            .add_fragment(yaml("invalid: nope", "invalid", &["b"]))
            .unwrap();
        inventory
            .add_fragment(yaml("only: '42'", "specific", &["c", "d"]))
            .unwrap();
        let mut options = ValidationOptions::new(SchemaName::CvDeploy);
        options.validation_threads = NonZeroUsize::new(workers);
        options.validation.return_coercion_infos = true;
        inventory.merge_and_validate(&store, &options).unwrap()
    };
    let serial = validate(1);
    let parallel = validate(2);
    assert_eq!(
        serial.devices.keys().collect::<Vec<_>>(),
        parallel.devices.keys().collect::<Vec<_>>()
    );
    for (device, serial_device) in &serial.devices {
        let parallel = &parallel.devices[device];
        assert_eq!(serial_device.validated_data, parallel.validated_data);
        assert_eq!(serial_device.validation.errors, parallel.validation.errors);
        assert_eq!(
            serial_device.validation.warnings,
            parallel.validation.warnings
        );
        assert_eq!(serial_device.validation.infos, parallel.validation.infos);
    }
    assert!(Arc::ptr_eq(&parallel.devices["c"], &parallel.devices["d"]));
}

#[test]
fn distinct_roots_run_inside_the_requested_worker_pool_and_shared_roots_encode_once() {
    use std::sync::atomic::AtomicUsize;
    use std::sync::atomic::Ordering;

    static ENCODED: AtomicUsize = AtomicUsize::new(0);
    struct TrackedFragment(JsonFragment);
    impl InventoryFragment for TrackedFragment {
        type Storage = serde_json::Value;
        type Value<'input> = serde_json::Value;

        fn root(storage: &Self::Storage) -> Option<&Self::Value<'_>> {
            JsonFragment::root(storage)
        }

        fn decode(self) -> Result<ParsedFragment<Self::Storage>, AddFragmentError> {
            self.0.decode()
        }
        #[allow(
            clippy::panic_in_result_fn,
            reason = "Test adapter asserts its executor before encoding"
        )]
        fn encode_json(
            value: &MergedValue<'_, Self::Value<'_>>,
        ) -> Result<String, serde_json::Error> {
            assert!(rayon::current_thread_index().is_some());
            assert_eq!(rayon::current_num_threads(), 2);
            ENCODED.fetch_add(1, Ordering::Relaxed);
            JsonFragment::encode_json(value)
        }
    }
    let store = store();
    let mut inventory = Inventory::<TrackedFragment>::new();
    inventory
        .add_fragment(TrackedFragment(json_fragment(
            "{\"mtu\":\"1500\"}",
            &["a", "b", "c", "d"],
        )))
        .unwrap();
    inventory
        .add_fragment(TrackedFragment(json_fragment("{\"only\":1}", &["b"])))
        .unwrap();
    inventory
        .add_fragment(TrackedFragment(json_fragment("{\"only\":2}", &["c"])))
        .unwrap();
    let mut options = ValidationOptions::new(SchemaName::CvDeploy);
    options.validation_threads = NonZeroUsize::new(2);
    let output = inventory.merge_and_validate(&store, &options).unwrap();
    assert!(!output.has_errors());
    assert_eq!(ENCODED.load(Ordering::Relaxed), 3);
    assert!(Arc::ptr_eq(&output.devices["a"], &output.devices["d"]));
}

#[test]
fn yaml_json_output_keeps_large_numbers_floats_and_coerced_scalars() {
    let store = store();
    let text = "mtu: '1500'\nshared: {large: 12345678901234567890123456789012345678901234567890, unsigned: 18446744073709551615, fraction: 1.25, enabled: true, empty: null}";
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml(text, "fixture", &["a"]))
        .unwrap();
    // Force an expanded custom-data mapping, exercising both borrowed and expanded output.
    inventory
        .add_fragment(yaml("shared: {new: value}", "extra", &["a"]))
        .unwrap();
    let output = inventory
        .merge_and_validate(&store, &ValidationOptions::new(SchemaName::CvDeploy))
        .unwrap();
    assert!(!output.has_errors());
    let json: serde_json::Value =
        serde_json::from_str(output.devices["a"].validated_data.as_ref().unwrap()).unwrap();
    assert_eq!(json["mtu"], 1500);
    assert_eq!(
        json["shared"]["large"].to_string(),
        "12345678901234567890123456789012345678901234567890"
    );
    assert_eq!(
        json["shared"]["unsigned"].to_string(),
        "18446744073709551615"
    );
    assert_eq!(json["shared"]["fraction"], 1.25);
    assert_eq!(json["shared"]["enabled"], true);
    assert!(json["shared"]["empty"].is_null());
    assert_eq!(json["shared"]["new"], "value");
}

#[test]
fn json_encoding_rejects_unrepresentable_yaml_instead_of_silently_changing_it() {
    let store = store();
    for text in ["shared: {value: .inf}", "shared: {1: value}"] {
        let mut inventory = Inventory::<YamlFragment>::new();
        inventory
            .add_fragment(yaml(text, "fixture", &["a"]))
            .unwrap();
        assert!(matches!(
            inventory.merge_and_validate(&store, &ValidationOptions::new(SchemaName::CvDeploy)),
            Err(ValidationError::Json(_))
        ));
    }
}

#[test]
fn keyed_list_merges_keep_error_value_and_warning_key_spans_through_reordering_and_replacement() {
    let store = Store::from_json(
        &json!({"cv_deploy": {"type": "dict", "keys": {
            "interfaces": {"type": "list", "primary_key": "name", "items": {
                "type": "dict", "keys": {
                    "name": {"type": "str"}, "mtu": {"type": "int"},
                    "legacy": {"type": "str", "deprecation": {"warning": true}}
                }
            }}
        }}})
        .to_string(),
    )
    .unwrap();
    let base = "interfaces:\n  - name: Ethernet1\n    mtu: bad-base\n    legacy: old\n";
    let next = "interfaces:\n  - name: Ethernet2\n    mtu: bad-next\n  - name: Ethernet1\n    legacy: new\n";
    for list_merge in [ListMerge::Prepend, ListMerge::Replace] {
        let mut inventory = Inventory::<YamlFragment>::new();
        inventory
            .add_fragment(yaml(base, "base", &["a", "b"]))
            .unwrap();
        let mut specific = yaml(next, "specific", &["a"]);
        specific.merge.list_merge = list_merge;
        inventory.add_fragment(specific).unwrap();
        let output = inventory
            .merge_and_validate(&store, &ValidationOptions::new(SchemaName::CvDeploy))
            .unwrap();
        let result = &output.devices["a"];
        let expected = if list_merge == ListMerge::Replace {
            vec![("specific", next, "bad-next", "0")]
        } else {
            vec![
                ("specific", next, "bad-next", "0"),
                ("base", base, "bad-base", "1"),
            ]
        };
        assert_eq!(result.validation.errors.len(), expected.len());
        for (error, (source, text, token, index)) in result.validation.errors.iter().zip(expected) {
            assert_eq!(error.source.as_deref(), Some(source));
            let start = text.find(token).unwrap();
            assert_eq!(
                error.span,
                Some(validation::feedback::SourceSpan {
                    start,
                    end: start + token.len()
                })
            );
            assert_eq!(
                Vec::<String>::from(error.path.clone()),
                ["interfaces", index, "mtu"]
            );
        }
        assert_eq!(result.validation.warnings.len(), 1);
        let warning = &result.validation.warnings[0];
        assert_eq!(warning.source.as_deref(), Some("specific"));
        let start = next.find("legacy").unwrap();
        assert_eq!(
            warning.span,
            Some(validation::feedback::SourceSpan {
                start,
                end: start + "legacy".len()
            })
        );
        assert_eq!(
            Vec::<String>::from(warning.path.clone()),
            ["interfaces", "1", "legacy"]
        );
        assert_eq!(
            output.devices["b"].validation.errors[0].source.as_deref(),
            Some("base")
        );
    }
}

fn avd_design_store() -> Store {
    let list = |primary_key| {
        json!({
            "type": "list",
            "primary_key": primary_key,
            "items": {"type": "dict", "keys": {
                "id": {"type": "int"}, "name": {"type": "str"},
                "old": {"type": "int"}, "new": {"type": "int"}
            }}
        })
    };
    let selectors = json!({"type": "list", "primary_key": "key", "items": {
        "type": "dict", "keys": {"key": {"type": "str", "convert_to_lower_case": true}}
    }});
    Store::from_json(
        &json!({
            "avd_design": {"type": "dict", "keys": {
                "node_type_keys": selectors,
                "custom_node_type_keys": selectors,
                "mtu": {"type": "int"},
                "custom_structured_configuration_prefix": {
                    "type": "list", "default": ["site_"], "items": {"type": "str"}
                }
            }, "dynamic_keys": {
                "node_type_keys.key": list("id"),
                "custom_node_type_keys.key": list("name")
            }},
            "eos_config": {"type": "dict", "keys": {"ports": list("name"), "long_ports": list("id")}}
        })
        .to_string(),
    )
    .unwrap()
}

struct CountedYaml(YamlFragment, Arc<std::sync::atomic::AtomicUsize>);

impl InventoryFragment for CountedYaml {
    type Storage = <YamlFragment as InventoryFragment>::Storage;
    type Value<'input> = <YamlFragment as InventoryFragment>::Value<'input>;

    fn root(storage: &Self::Storage) -> Option<&Self::Value<'_>> {
        YamlFragment::root(storage)
    }

    fn decode(self) -> Result<ParsedFragment<Self::Storage>, AddFragmentError> {
        self.1.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        self.0.decode()
    }

    fn encode_json(value: &MergedValue<'_, Self::Value<'_>>) -> Result<String, serde_json::Error> {
        YamlFragment::encode_json(value)
    }
}

#[test]
fn avd_design_reuses_parsed_fragments_and_merges_using_the_effective_device_schema() {
    let store = avd_design_store();
    let mut inventory = Inventory::<CountedYaml>::new();
    let parses = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    for fragment in [
        yaml(
            "tenant: [{id: '010', name: left, old: 1}]\nsite_ports: [{name: Ethernet1, old: 1}]",
            "base",
            &["a", "b", "c", "shared-a"],
        ),
        yaml(
            "node_type_keys: [{key: TENANT}]",
            "by-id",
            &["a", "c", "shared-a"],
        ),
        yaml("custom_node_type_keys: [{key: tenant}]", "by-name", &["b"]),
        yaml("mtu: '1500'", "unrelated", &["c"]),
        yaml(
            "tenant: [{id: 10, name: right, new: 2}]\nsite_ports: [{name: Ethernet1, new: 2}]",
            "overlay",
            &["a", "b", "c", "shared-a"],
        ),
    ] {
        inventory
            .add_fragment(CountedYaml(fragment, Arc::clone(&parses)))
            .unwrap();
    }
    let options = ValidationOptions::new(SchemaName::AvdDesign);
    let output = inventory.resolve_avd_design(&store, &options).unwrap();
    assert!(
        output.fragment_diagnostics().is_empty(),
        "{:?}",
        output.fragment_diagnostics()
    );
    assert!(std::ptr::eq(
        output.selectors_for_device("a").unwrap(),
        output.selectors_for_device("c").unwrap()
    ));
    assert!(!std::ptr::eq(
        output.selectors_for_device("a").unwrap(),
        output.selectors_for_device("b").unwrap()
    ));
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(
            &CountedYaml::encode_json(output.inputs_for_device("a").unwrap()).unwrap()
        )
        .unwrap(),
        json!({"node_type_keys":[{"key":"tenant"}], "tenant":[{"id":10,"name":"right","old":1,"new":2}], "site_ports":[{"name":"Ethernet1","old":1,"new":2}]})
    );
    let by_name = output.inputs_for_device("b").unwrap();
    assert_eq!(
        by_name
            .get("tenant")
            .unwrap()
            .as_sequence()
            .unwrap()
            .iter()
            .count(),
        2
    );
    assert_eq!(
        output
            .inputs_for_device("c")
            .unwrap()
            .get("mtu")
            .unwrap()
            .as_i64(),
        Some(1500)
    );
    let encoded = inventory.merge_and_validate(&store, &options).unwrap();
    assert!(!encoded.has_errors());
    assert!(Arc::ptr_eq(
        &encoded.devices["a"],
        &encoded.devices["shared-a"]
    ));
    assert!(!Arc::ptr_eq(&encoded.devices["a"], &encoded.devices["b"]));
    assert_eq!(parses.load(std::sync::atomic::Ordering::Relaxed), 5);
}

#[test]
fn avd_design_errors_gate_the_next_pass_and_keep_the_original_payload_span() {
    let store = avd_design_store();
    let options = ValidationOptions::new(SchemaName::AvdDesign);
    for (selector, pass, expected_source) in [
        (
            "node_type_keys: not-a-list",
            FragmentPass::Selectors,
            "selectors.yml",
        ),
        (
            "node_type_keys: [{key: tenant}]",
            FragmentPass::Full,
            "payload.yml",
        ),
    ] {
        let mut inventory = Inventory::<YamlFragment>::new();
        let payload = "tenant: [{id: invalid, name: left}]";
        inventory
            .add_fragment(yaml(selector, "selectors.yml", &["leaf"]))
            .unwrap();
        inventory
            .add_fragment(yaml(payload, "payload.yml", &["leaf"]))
            .unwrap();
        let mut replacement = yaml(
            "tenant: [{id: 10, name: right}]",
            "replacement.yml",
            &["leaf"],
        );
        replacement.merge.list_merge = ListMerge::Replace;
        inventory.add_fragment(replacement).unwrap();
        let result = inventory.merge_and_validate(&store, &options).unwrap();
        assert!(result.has_errors());
        assert!(result.devices.is_empty());
        let [diagnostic] = result.fragment_diagnostics.as_slice() else {
            panic!("expected one invalid fragment")
        };
        assert_eq!(diagnostic.pass, pass);
        assert_eq!(diagnostic.devices, ["leaf"]);
        assert_eq!(diagnostic.source.as_ref(), expected_source);
        if pass == FragmentPass::Full {
            let error = diagnostic
                .result
                .errors
                .iter()
                .find(|error| error.path.to_string() == "tenant[0].id")
                .unwrap();
            let span = error.span.as_ref().unwrap();
            assert_eq!(payload.get(span.start..span.end), Some("invalid"));
        }
    }
}

#[test]
fn avd_design_distinguishes_absent_and_explicitly_empty_prefix_selectors() {
    let store = avd_design_store();
    let options = ValidationOptions::new(SchemaName::AvdDesign);
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml(
            "site_ports: [{name: Ethernet1}]",
            "payload.yml",
            &["uses-default", "clears-default"],
        ))
        .unwrap();
    inventory
        .add_fragment(yaml(
            "custom_structured_configuration_prefix: []",
            "selectors.yml",
            &["clears-default"],
        ))
        .unwrap();
    let outcome = inventory.resolve_avd_design(&store, &options).unwrap();
    assert!(outcome.has_errors());
    assert!(outcome.inputs_for_device("uses-default").is_none());
    let [diagnostic] = outcome.fragment_diagnostics() else {
        panic!("expected one invalid scope")
    };
    assert_eq!(diagnostic.pass, FragmentPass::Full);
    assert_eq!(diagnostic.devices, ["clears-default"]);
    assert_eq!(diagnostic.result.errors[0].path.to_string(), "site_ports");
    assert!(outcome.selectors_for_device("uses-default").is_none());
    assert!(
        outcome
            .selectors_for_device("clears-default")
            .unwrap()
            .get("custom_structured_configuration_prefix")
            .is_some()
    );
}

fn equivalent_resolver_inventory(payload: &str) -> Inventory<YamlFragment> {
    let mut inventory = Inventory::<YamlFragment>::new();
    for fragment in [
        yaml(payload, "payload.yml", &["leaf-a", "leaf-b"]),
        yaml(
            "tenant: [{id: 10, name: right, new: 2}]",
            "overlay.yml",
            &["leaf-a", "leaf-b"],
        ),
        yaml(
            "node_type_keys: [{key: TENANT}, {key: spare}]",
            "leaf-a.yml",
            &["leaf-a"],
        ),
        yaml(
            "node_type_keys: [{key: spare}, {key: tenant}]",
            "leaf-b.yml",
            &["leaf-b"],
        ),
    ] {
        inventory.add_fragment(fragment).unwrap();
    }
    inventory
}

#[test]
fn equivalent_resolvers_share_a_merged_prefix_across_different_selector_histories() {
    let store = avd_design_store();
    let inventory = equivalent_resolver_inventory("tenant: [{id: '010', name: left, old: 1}]");
    let output = inventory
        .resolve_avd_design(&store, &ValidationOptions::new(SchemaName::AvdDesign))
        .unwrap();
    assert!(!output.has_errors());
    let leaf_a = output.inputs_for_device("leaf-a").unwrap();
    let leaf_b = output.inputs_for_device("leaf-b").unwrap();
    assert!(!std::ptr::eq(leaf_a, leaf_b));
    for device in ["leaf-a", "leaf-b"] {
        let selector = output
            .selectors_for_device(device)
            .unwrap()
            .get("node_type_keys")
            .unwrap();
        assert_eq!(
            selector.source().map(AsRef::as_ref),
            Some(format!("{device}.yml").as_str())
        );
    }
    let tenant_a = leaf_a.get("tenant").unwrap();
    let tenant_b = leaf_b.get("tenant").unwrap();
    let (
        Some(schema_merge::MergedSequence::Expanded(entries_a)),
        Some(schema_merge::MergedSequence::Expanded(entries_b)),
    ) = (tenant_a.as_sequence(), tenant_b.as_sequence())
    else {
        panic!("expected merged tenant lists");
    };
    assert_eq!(entries_a.len(), 1);
    assert!(std::ptr::eq(entries_a, entries_b));
}

#[test]
fn equivalent_resolvers_report_one_fragment_failure_for_all_affected_devices() {
    let store = avd_design_store();
    let payload = "tenant: [{id: invalid, name: left}]";
    let inventory = equivalent_resolver_inventory(payload);
    let output = inventory
        .resolve_avd_design(&store, &ValidationOptions::new(SchemaName::AvdDesign))
        .unwrap();
    assert!(output.has_errors());
    let [diagnostic] = output.fragment_diagnostics() else {
        panic!("expected one validation result for the shared resolver");
    };
    assert_eq!(diagnostic.devices, ["leaf-a", "leaf-b"]);
    assert_eq!(diagnostic.source.as_ref(), "payload.yml");
    let error = diagnostic
        .result
        .errors
        .iter()
        .find(|error| error.path.to_string() == "tenant[0].id")
        .unwrap();
    let span = error.span.as_ref().unwrap();
    assert_eq!(payload.get(span.start..span.end), Some("invalid"));
}

#[test]
fn overlapping_prefixes_in_different_orders_keep_separate_resolvers() {
    let store = avd_design_store();
    let mut inventory = Inventory::<YamlFragment>::new();
    for fragment in [
        yaml(
            "site_long_ports: [{id: 10, name: left}]",
            "base.yml",
            &["leaf-a", "leaf-b"],
        ),
        yaml(
            "site_long_ports: [{id: 10, name: right}]",
            "overlay.yml",
            &["leaf-a", "leaf-b"],
        ),
        yaml(
            "custom_structured_configuration_prefix: [site_, site_long_]",
            "leaf-a.yml",
            &["leaf-a"],
        ),
        yaml(
            "custom_structured_configuration_prefix: [site_long_, site_]",
            "leaf-b.yml",
            &["leaf-b"],
        ),
    ] {
        inventory.add_fragment(fragment).unwrap();
    }
    let output = inventory
        .resolve_avd_design(&store, &ValidationOptions::new(SchemaName::AvdDesign))
        .unwrap();
    assert!(!output.has_errors());
    for (device, expected) in [("leaf-a", 1), ("leaf-b", 2)] {
        let value = output
            .inputs_for_device(device)
            .unwrap()
            .get("site_long_ports")
            .unwrap();
        assert_eq!(value.as_sequence().unwrap().iter().count(), expected);
    }
}

fn consistency_store() -> Store {
    Store::from_json(r#"{
        "eos_config": {"type": "dict"},
        "avd_design": {"type": "dict", "keys": {
            "hostname": {"type": "str", "required": true},
            "asn": {"type": "int", "required": true},
            "legacy": {"type": "str", "deprecation": {"warning": true, "new_key": "replacement"}},
            "replacement": {"type": "str"},
            "members": {"type": "list", "min_length": 2, "items": {"type": "str"}},
            "node_type_keys": {"type": "list", "items": {"type": "dict", "keys": {"key": {"type": "str"}}}}
        }, "dynamic_keys": {
            "node_type_keys.key": {"type": "list", "max_length": 2, "primary_key": "id",
                "unique_keys": ["alias"], "items": {"type": "dict", "keys": {
                    "id": {"type": "int"}, "alias": {"type": "str"}
                }}
            }
        }}
    }"#).unwrap()
}

#[test]
fn avd_design_checks_required_fields_and_list_minimum_after_assembly() {
    let store = consistency_store();
    let options = ValidationOptions::new(SchemaName::AvdDesign);
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml(
            "hostname: leaf\nmembers: [a]",
            "base.yml",
            &["leaf1", "leaf2"],
        ))
        .unwrap();
    inventory
        .add_fragment(yaml(
            "asn: '65001'\nmembers: [b]",
            "extra.yml",
            &["leaf1", "leaf2"],
        ))
        .unwrap();

    let output = inventory.resolve_avd_design(&store, &options).unwrap();
    assert!(!output.has_errors());
    let first = output.inputs_for_device("leaf1").unwrap();
    assert!(std::ptr::eq(
        first,
        output.inputs_for_device("leaf2").unwrap()
    ));
    assert!(std::ptr::eq(
        output.consistency_for_device("leaf1").unwrap(),
        output.consistency_for_device("leaf2").unwrap()
    ));
    let asn = first.get("asn").unwrap();
    assert_eq!(asn.as_i64(), Some(65001));
    assert_eq!(asn.source().map(AsRef::as_ref), Some("extra.yml"));
    assert_eq!(
        first
            .get("members")
            .unwrap()
            .as_sequence()
            .unwrap()
            .iter()
            .count(),
        2
    );
}

#[test]
fn consistency_reports_cross_fragment_conflicts_and_withholds_all_device_data() {
    use validation::feedback::ErrorIssue;
    use validation::feedback::Type;
    use validation::feedback::Violation;

    let store = consistency_store();
    let options = ValidationOptions::new(SchemaName::AvdDesign);
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml(
            "asn: null\nmembers: [a]\nlegacy: old\ntenant: [{id: 1, alias: repeated}]",
            "first.yml",
            &["leaf1", "leaf2"],
        ))
        .unwrap();
    inventory.add_fragment(yaml(
        "replacement: new\nnode_type_keys: [{key: tenant}]\ntenant: [{id: 2, alias: repeated}, {id: 3, alias: other}]", "second.yml", &["leaf1", "leaf2"],
    )).unwrap();
    inventory
        .add_fragment(yaml("hostname: valid\nasn: 65002", "valid.yml", &["leaf3"]))
        .unwrap();

    let output = inventory.resolve_avd_design(&store, &options).unwrap();
    assert!(output.has_errors());
    for device in ["leaf1", "leaf2", "leaf3"] {
        assert!(output.inputs_for_device(device).is_none());
    }
    assert_eq!(
        output
            .consistency_for_device("leaf3")
            .unwrap()
            .errors
            .as_slice(),
        []
    );
    let result = output.consistency_for_device("leaf1").unwrap();
    assert!(std::ptr::eq(
        result,
        output.consistency_for_device("leaf2").unwrap()
    ));
    assert_eq!(result.warnings.as_slice(), []);
    let [fragment_diagnostic] = output.fragment_diagnostics() else {
        panic!("expected the original deprecation warning from fragment conformance");
    };
    assert_eq!(fragment_diagnostic.result.warnings.len(), 1);
    assert_eq!(fragment_diagnostic.result.errors.as_slice(), []);
    assert_eq!(result.errors.len(), 7);

    assert!(result.resolved_root_keys.contains_key("tenant"));
    for error in &result.errors {
        match &error.issue {
            ErrorIssue::Violation(Violation::MissingRequiredKey { key }) => {
                assert_eq!(key, "hostname");
            }
            ErrorIssue::Violation(Violation::InvalidType {
                expected: Type::Int,
                found: Type::Null,
            }) => {
                assert_eq!(error.path.to_string(), "asn");
                assert_eq!(error.source.as_deref(), Some("first.yml"));
            }
            ErrorIssue::Violation(Violation::LengthBelowMinimum {
                minimum: 2,
                found: 1,
            }) => assert_eq!(error.path.to_string(), "members"),
            ErrorIssue::Violation(Violation::LengthAboveMaximum {
                maximum: 2,
                found: 3,
            }) => {
                assert_eq!(error.path.to_string(), "tenant");
                assert_eq!(error.source.as_deref(), Some("first.yml"));
                assert_eq!(
                    error.contributing_locations[0].source.as_deref(),
                    Some("second.yml")
                );
            }
            ErrorIssue::Violation(Violation::ValueNotUnique { other_source, .. }) => {
                assert!(matches!(
                    error.path.to_string().as_str(),
                    "tenant[0].alias" | "tenant[1].alias"
                ));
                assert_ne!(error.source, *other_source);
                assert!(error.span.is_some());
            }
            ErrorIssue::Violation(Violation::DeprecatedConflict { other_path, .. }) => {
                assert_eq!(other_path.to_string(), "replacement");
                assert_eq!(error.source.as_deref(), Some("first.yml"));
            }
            unexpected => panic!("unexpected consistency diagnostic: {unexpected:?}"),
        }
    }
    let json = inventory.merge_and_validate(&store, &options).unwrap();
    assert!(json.has_errors());
    assert_eq!(json.devices["leaf1"].validation.errors.len(), 7);
    assert!(
        json.devices
            .values()
            .all(|device| device.validated_data.is_none())
    );
}

#[test]
fn reports_deprecations_and_shared_errors_as_inventory_issues() {
    let store = consistency_store();
    let options = ValidationOptions::new(SchemaName::AvdDesign);
    let mut inventory = Inventory::<YamlFragment>::new();
    inventory
        .add_fragment(yaml(
            "legacy: old\nasn: 65001",
            "shared.yml",
            &["leaf1", "leaf2"],
        ))
        .unwrap();

    let output = inventory.resolve_avd_design(&store, &options).unwrap();
    let issues = output.validation_issues();
    let [warning, error] = issues.as_slice() else {
        panic!("expected one warning and one shared error");
    };
    assert_eq!(warning.kind, IssueKind::Deprecation);
    assert_eq!(warning.severity, IssueSeverity::Warning);
    assert_eq!(warning.source.as_deref(), Some("shared.yml"));
    assert_eq!(warning.path, ["legacy"]);
    assert_eq!(error.severity, IssueSeverity::Error);
    assert!(error.message.contains("hostname"));
    assert!(
        issues
            .iter()
            .all(|issue| issue.devices.as_ref() == ["leaf1", "leaf2"])
    );
}

#[test]
fn pyvalue_inventory_merges_typed_keys_and_validates_owned_values() {
    use pyvalue::PyInteger;
    use pyvalue::PyValue;
    let string = |text: &str| PyValue::String(text.into());
    let integer = || PyValue::Int(PyInteger::Small(1));
    let mut inventory = Inventory::<PyValueFragment>::new();
    for value in [
        PyValue::Dict(vec![
            (string("mtu"), string("1500")),
            (
                string("shared"),
                PyValue::Dict(vec![
                    (integer(), string("integer")),
                    (string("1"), string("string")),
                ]),
            ),
        ]),
        PyValue::Dict(vec![(
            string("shared"),
            PyValue::Dict(vec![(integer(), string("updated"))]),
        )]),
    ] {
        inventory
            .add_fragment(PyValueFragment {
                value,
                source: "python".into(),
                devices: vec!["leaf".into()],
                merge: MergeOptions::default(),
            })
            .unwrap();
    }
    let output = inventory
        .merge_and_validate(&store(), &ValidationOptions::new(SchemaName::CvDeploy))
        .unwrap();
    assert!(!output.has_errors());
    let text = output.devices["leaf"].validated_data.as_ref().unwrap();
    assert!(text.contains("\"mtu\":1500"));
    assert!(text.contains("\"shared\":{\"1\":\"updated\",\"1\":\"string\"}"));
}

#[derive(Debug)]
struct DeferredJson {
    selectors: serde_json::Value,
    full: serde_json::Value,
    loads: Arc<std::sync::Mutex<Vec<&'static str>>>,
    fail: bool,
}

#[allow(
    clippy::panic_in_result_fn,
    clippy::unwrap_in_result,
    reason = "Test adapter checks requested schemas and records calls in an unpoisoned mutex"
)]
impl InventoryFragment for DeferredJson {
    type Storage = Self;
    type Value<'input> = serde_json::Value;

    fn root(_storage: &Self::Storage) -> Option<&Self::Value<'_>> {
        None
    }

    fn decode(self) -> Result<ParsedFragment<Self::Storage>, AddFragmentError> {
        assert!(self.selectors.is_object() && self.full.is_object());
        Ok(ParsedFragment {
            value: self,
            source: "deferred".into(),
            devices: vec!["leaf".into()],
            merge: MergeOptions::default(),
        })
    }

    fn load<'input>(
        storage: &'input Self::Storage,
        schema: FragmentSchema<'_, '_, '_>,
    ) -> Result<&'input Self::Value<'input>, ValidationError> {
        if storage.fail {
            return Err(ValidationError::Load("materialization failed".into()));
        }
        let (phase, value) = match schema {
            FragmentSchema::Selectors(_) => {
                assert!(schema.includes("node_type_keys"));
                assert!(!schema.includes("mtu"));
                ("selectors", &storage.selectors)
            }
            FragmentSchema::Resolved(_) => {
                assert!(schema.includes("tenant"));
                assert!(schema.includes("mtu"));
                ("full", &storage.full)
            }
            FragmentSchema::Static(_) => {
                assert!(schema.includes("mtu"));
                ("static", &storage.full)
            }
        };
        storage.loads.lock().unwrap().push(phase);
        Ok(value)
    }

    fn encode_json(value: &MergedValue<'_, Self::Value<'_>>) -> Result<String, serde_json::Error> {
        JsonFragment::encode_json(value)
    }
}

#[test]
fn deferred_fragments_load_selectors_before_resolved_roots_and_gate_on_conformance() {
    for valid in [true, false] {
        let selectors = if valid {
            json!({"node_type_keys": [{"key": "TENANT"}]})
        } else {
            json!({"node_type_keys": "invalid"})
        };
        let loads = Arc::new(std::sync::Mutex::new(Vec::new()));
        let mut inventory = Inventory::<DeferredJson>::new();
        inventory
            .add_fragment(DeferredJson {
                selectors,
                full: json!({"mtu": "1500", "tenant": [{"id": "10"}]}),
                loads: Arc::clone(&loads),
                fail: false,
            })
            .unwrap();
        assert!(loads.lock().unwrap().is_empty());
        let output = inventory
            .merge_and_validate(
                &avd_design_store(),
                &ValidationOptions::new(SchemaName::AvdDesign),
            )
            .unwrap();
        if valid {
            assert!(!output.has_errors());
            assert_eq!(*loads.lock().unwrap(), ["selectors", "full"]);
            let data: serde_json::Value =
                serde_json::from_str(output.devices["leaf"].validated_data.as_ref().unwrap())
                    .unwrap();
            assert_eq!(data["mtu"], 1500);
            assert_eq!(data["tenant"][0]["id"], 10);
        } else {
            assert!(output.has_errors());
            assert!(output.devices.is_empty());
            assert_eq!(*loads.lock().unwrap(), ["selectors"]);
        }
    }
}

#[test]
fn deferred_fragments_load_static_schemas_and_preserve_load_errors() {
    for fail in [false, true] {
        let loads = Arc::new(std::sync::Mutex::new(Vec::new()));
        let mut inventory = Inventory::<DeferredJson>::new();
        inventory
            .add_fragment(DeferredJson {
                selectors: json!({}),
                full: json!({"mtu": "1500"}),
                loads: Arc::clone(&loads),
                fail,
            })
            .unwrap();
        let output =
            inventory.merge_and_validate(&store(), &ValidationOptions::new(SchemaName::CvDeploy));
        if fail {
            let error = output.unwrap_err();
            assert!(matches!(error, ValidationError::Load(_)));
            assert_eq!(
                error.to_string(),
                "Could not load fragment: materialization failed"
            );
        } else {
            let output = output.unwrap();
            assert!(!output.has_errors());
            assert_eq!(*loads.lock().unwrap(), ["static"]);
            assert_eq!(
                output.devices["leaf"].validated_data.as_deref(),
                Some("{\"mtu\":1500}")
            );
        }
    }
}
