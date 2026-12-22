// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Shared backend behavior and YAML provenance tests.

#[cfg(test)]
#[allow(
    clippy::unwrap_used,
    clippy::indexing_slicing,
    clippy::panic,
    reason = "Tests assert known fixture structures directly"
)]
mod tests {
    use std::sync::Arc;

    use avdschema::SchemaName;
    use avdschema::Store;
    use schema_merge::ListMerge;
    use schema_merge::MergeError;
    use schema_merge::MergeMode;
    use schema_merge::MergeOptions;
    use schema_merge::MergeableValue as _;
    use schema_merge::MergedValue;
    use schema_merge::NoSchema;
    use schema_merge::SameKeyStrategy;
    use schema_merge::StoreSchema;
    use schema_merge::merge;
    use schema_merge::merge_borrowed;
    use serde_json::Value;
    use serde_json::json;
    use validation::ValidatableMapping as _;
    use validation::ValidatableMappingPair as _;
    use validation::ValidatableSequence as _;
    use validation::ValidatableSequenceItem as _;
    use validation::ValidatableValue as _;
    use yaml_parser::MappingPair;
    use yaml_parser::Node;
    use yaml_parser::Value as YamlValue;
    use yaml_parser::parse_with_source;

    fn store() -> Store {
        Store::from_json(&json!({
            "eos_config": {"type": "dict"},
            "avd_design": {
                "type": "dict",
                "keys": {
                    "items": {
                        "type": "list", "primary_key": "name",
                        "allow_duplicate_primary_key": true,
                        "items": {"type": "dict", "keys": {
                            "name": {"type": "str"},
                            "children": {"type": "list", "primary_key": "id", "items": {"type": "dict"}}
                        }}
                    },
                    "interfaces": {"type": "list", "primary_key": "name", "items": {"type": "dict"}},
                    "scalar": {"type": "str"}
                },
                "dynamic_keys": {
                    "node_type_keys.key": {"type": "dict", "keys": {
                        "items": {"type": "list", "primary_key": "name", "items": {"type": "dict"}}
                    }}
                }
            }
        }).to_string()).unwrap()
    }

    fn yaml(text: &str, source: &str) -> Node<'static> {
        let (mut documents, errors) = parse_with_source(text, Some(Arc::from(source)));
        assert!(errors.is_empty(), "{errors:?}");
        assert_eq!(documents.len(), 1);
        documents.remove(0)
    }

    #[test]
    fn incoming_inputs_select_their_own_merge_behavior_and_keep_provenance() {
        use schema_merge::MergeInput;
        use schema_merge::merge_inputs;

        let inputs = [
            json!({"nested": {"old": 1}, "list": [1]}),
            json!({"nested": {"site": 2}, "list": [2]}),
            json!({"nested": {"replacement": 3}, "list": [3]}),
            json!({"nested": {"last": 4}, "list": [4]}),
        ];
        let options = [
            MergeOptions::default(),
            MergeOptions::default(),
            MergeOptions {
                mode: MergeMode::Shallow,
                ..MergeOptions::default()
            },
            MergeOptions {
                list_merge: ListMerge::Replace,
                ..MergeOptions::default()
            },
        ];
        let yaml_inputs: Vec<_> = inputs
            .iter()
            .enumerate()
            .map(|(index, value)| yaml(&value.to_string(), &format!("fragment-{index}")))
            .collect();
        let incoming = |count| {
            inputs
                .iter()
                .zip(options)
                .take(count)
                .skip(1)
                .map(|(value, options)| MergeInput {
                    value: value.clone(),
                    options,
                })
        };
        let prefix = merge_inputs(inputs[0].clone(), incoming(2), &NoSchema).unwrap();
        assert_eq!(
            prefix,
            json!({"nested": {"old": 1, "site": 2}, "list": [1, 2]})
        );
        let expected = json!({"nested": {"replacement": 3, "last": 4}, "list": [4]});
        let owned = merge_inputs(inputs[0].clone(), incoming(inputs.len()), &NoSchema).unwrap();
        assert_eq!(owned, expected);
        let owned_yaml = merge_inputs(
            yaml_inputs[0].clone(),
            yaml_inputs
                .iter()
                .zip(options)
                .skip(1)
                .map(|(value, options)| MergeInput {
                    value: value.clone(),
                    options,
                }),
            &NoSchema,
        )
        .unwrap();
        assert_eq!(owned_yaml.identity(), expected.identity());
        let borrowed = merge_inputs(
            MergedValue::new(&inputs[0]),
            inputs
                .iter()
                .zip(options)
                .skip(1)
                .map(|(value, options)| MergeInput {
                    value: MergedValue::new(value),
                    options,
                }),
            &NoSchema,
        )
        .unwrap();
        assert_eq!(borrowed.identity(), expected.identity());
        let borrowed_yaml = merge_inputs(
            MergedValue::new(&yaml_inputs[0]),
            yaml_inputs
                .iter()
                .zip(options)
                .skip(1)
                .map(|(value, options)| MergeInput {
                    value: MergedValue::new(value),
                    options,
                }),
            &NoSchema,
        )
        .unwrap();
        assert_eq!(borrowed_yaml.identity(), expected.identity());
        let nested = borrowed_yaml.get("nested").unwrap();
        for (key, source) in [("replacement", "fragment-2"), ("last", "fragment-3")] {
            let value = nested.get(key).unwrap();
            assert_eq!(value.source().unwrap().as_ref(), source);
            let original_nested = yaml_inputs[if key == "replacement" { 2 } else { 3 }]
                .get("nested")
                .unwrap();
            assert_eq!(
                value.source_span(),
                original_nested.get(key).unwrap().source_span()
            );
        }
    }

    #[test]
    fn scalar_access_exposes_coerced_values_without_exposing_container_origins() {
        let input = yaml("number: '123'", "fixture");
        let merged = MergedValue::new(&input);
        assert!(merged.as_scalar().is_none());
        let original = merged.get("number").unwrap();
        let coerced = original.coerce_int(123);
        let scalar = coerced.as_scalar().unwrap();
        assert_eq!(scalar.as_i64(), Some(123));
        assert_eq!(scalar.source, input.source);
        assert_eq!(scalar.source_span(), original.source_span());
    }

    #[allow(
        clippy::needless_pass_by_value,
        reason = "Fixture expectations are convenient owned JSON literals"
    )]
    fn check(base: Value, next: Value, options: MergeOptions, expected: Value) {
        let store = store();
        let schema = StoreSchema::new(&store, SchemaName::AvdDesign).unwrap();
        let yaml_base = yaml(&base.to_string(), "base");
        let yaml_next = yaml(&next.to_string(), "next");
        let borrowed_json = merge_borrowed(&base, [&next], &schema, options).unwrap();
        assert_eq!(
            borrowed_json.to_feedback_value(),
            expected.to_feedback_value()
        );
        assert_eq!(
            borrowed_json.clone_to_coerced().to_feedback_value(),
            expected.to_feedback_value()
        );
        let borrowed_yaml = merge_borrowed(&yaml_base, [&yaml_next], &schema, options).unwrap();
        assert_eq!(
            borrowed_yaml.to_feedback_value(),
            expected.to_feedback_value()
        );
        assert_eq!(
            borrowed_yaml.clone_to_coerced().to_feedback_value(),
            expected.to_feedback_value()
        );
        assert_eq!(merge(base, [next], &schema, options).unwrap(), expected);
        let merged = merge(yaml_base, [yaml_next], &schema, options).unwrap();
        assert_eq!(serde_json::to_value(&merged.value).unwrap(), expected);
    }

    #[test]
    fn shallow_update_replaces_complete_values() {
        check(
            json!({"nested": {"keep": true, "change": 1}, "items": [{"name": "a", "keep": true}], "keep": 3}),
            json!({"nested": {"change": 2}, "items": [{"name": "a"}], "new": 4}),
            MergeOptions {
                mode: MergeMode::Shallow,
                ..MergeOptions::default()
            },
            json!({"nested": {"change": 2}, "items": [{"name": "a"}], "keep": 3, "new": 4}),
        );
    }

    #[test]
    fn nested_primary_keys_keep_base_order_and_merge_at_the_correct_path() {
        check(
            json!({"items": [
                {"name": "a", "children": [{"id": 10, "old": true}, {"id": 30}]},
                {"name": "b", "keep": true}
            ]}),
            json!({"items": [
                {"name": "a", "children": [{"id": 10, "new": true}, {"id": 20}]},
                {"name": "c"}
            ]}),
            MergeOptions::default(),
            json!({"items": [
                {"name": "a", "children": [{"id": 10, "old": true, "new": true}, {"id": 30}, {"id": 20}]},
                {"name": "b", "keep": true}, {"name": "c"}
            ]}),
        );
    }

    #[test]
    fn list_strategies_preserve_expected_membership_and_order() {
        for (strategy, expected) in [
            (ListMerge::Replace, json!([2, 3, 3])),
            (ListMerge::Keep, json!([1, 2, 2])),
            (ListMerge::KeepMerge, json!([1, 2, 2])),
            (ListMerge::Append, json!([1, 2, 2, 2, 3, 3])),
            (ListMerge::Prepend, json!([2, 3, 3, 1, 2, 2])),
            (ListMerge::AppendUnique, json!([1, 2, 2, 3])),
            (ListMerge::PrependUnique, json!([2, 3, 3, 1])),
        ] {
            check(
                json!({"plain": [1, 2, 2]}),
                json!({"plain": [2, 3, 3]}),
                MergeOptions {
                    list_merge: strategy,
                    ..MergeOptions::default()
                },
                json!({"plain": expected}),
            );
        }
    }

    #[test]
    fn append_unique_checks_incoming_items_against_the_growing_result() {
        for base in [json!([]), json!([{"id": 1}, {"id": 1}])] {
            let mut expected = base.clone();
            expected
                .as_array_mut()
                .unwrap()
                .extend([json!({"id": 2, "values": [1, 2]}), json!([3, 4])]);
            check(
                base,
                json!([
                    {"id": 2, "values": [1, 2]},
                    [3, 4],
                    {"values": [1, 2], "id": 2},
                    [3, 4]
                ]),
                MergeOptions {
                    list_merge: ListMerge::AppendUnique,
                    ..MergeOptions::default()
                },
                expected,
            );
        }

        let base = yaml("- # base\n  a\n- # base duplicate\n  a\n", "base");
        let next = yaml(
            "- # already present\n  a\n- # first new item\n  c\n- # duplicate new item\n  c\n",
            "next",
        );
        let base_items = base.as_sequence().unwrap();
        let next_items = next.as_sequence().unwrap();
        let expected_items = [&base_items[0], &base_items[1], &next_items[1]];
        let options = MergeOptions {
            list_merge: ListMerge::AppendUnique,
            ..MergeOptions::default()
        };
        let owned = merge(base.clone(), [next.clone()], &NoSchema, options).unwrap();
        let owned_items = owned.as_sequence().unwrap();
        assert_eq!(owned_items.len(), expected_items.len());
        for (actual, expected) in owned_items.iter().zip(expected_items) {
            assert_eq!(actual, expected);
        }
        let borrowed = merge_borrowed(&base, [&next], &NoSchema, options).unwrap();
        let schema_merge::MergedSequence::Expanded(items) = borrowed.as_sequence().unwrap() else {
            panic!("expected expanded sequence")
        };
        assert_eq!(items.len(), expected_items.len());
        for (actual, expected) in items.iter().zip(expected_items) {
            // Keep the first occurrence's item and value metadata, including comments.
            assert!(std::ptr::eq(actual.original().unwrap(), expected));
            let value = schema_merge::MergeableItem::value(actual);
            assert_eq!(value.source(), expected.node.source.as_ref());
            assert_eq!(value.source_span(), expected.node.source_span());
        }
    }

    #[test]
    fn primary_keys_are_merged_except_for_complete_replace_and_keep() {
        let base = json!({"items": [{"name": "a", "old": true}, {"name": "b"}]});
        let next = json!({"items": [{"name": "a", "new": true}, {"name": "c"}]});
        for (strategy, expected) in [
            (ListMerge::Replace, next.clone()),
            (ListMerge::Keep, base.clone()),
            (
                ListMerge::KeepMerge,
                json!({"items": [{"name": "a", "old": true, "new": true}, {"name": "b"}]}),
            ),
            (
                ListMerge::Append,
                json!({"items": [{"name": "a", "old": true, "new": true}, {"name": "b"}, {"name": "c"}]}),
            ),
            (
                ListMerge::Prepend,
                json!({"items": [{"name": "c"}, {"name": "a", "old": true, "new": true}, {"name": "b"}]}),
            ),
            (
                ListMerge::AppendUnique,
                json!({"items": [{"name": "a", "old": true, "new": true}, {"name": "b"}, {"name": "c"}]}),
            ),
            (
                ListMerge::PrependUnique,
                json!({"items": [{"name": "c"}, {"name": "a", "old": true, "new": true}, {"name": "b"}]}),
            ),
        ] {
            check(
                base.clone(),
                next.clone(),
                MergeOptions {
                    list_merge: strategy,
                    ..MergeOptions::default()
                },
                expected,
            );
        }
    }

    #[test]
    fn missing_null_and_duplicate_primary_keys_are_not_silently_collapsed() {
        check(
            json!({"items": [{"name": null, "old": true}, {"old": true}]}),
            json!({"items": [{"name": null, "new": true}, {"new": true}, {"name": "duplicate", "first": true}, {"name": "duplicate", "second": true}]}),
            MergeOptions::default(),
            json!({"items": [{"name": null, "old": true, "new": true}, {"old": true}, {"new": true}, {"name": "duplicate", "first": true}, {"name": "duplicate", "second": true}]}),
        );
        check(
            json!({"items": [{"name": "a", "first": true}, {"name": "a", "second": true}]}),
            json!({"items": [{"name": "a", "new": true}]}),
            MergeOptions::default(),
            json!({"items": [{"name": "a", "first": true, "new": true}, {"name": "a", "second": true, "new": true}]}),
        );
        for list_merge in [
            ListMerge::Append,
            ListMerge::AppendUnique,
            ListMerge::Prepend,
            ListMerge::PrependUnique,
            ListMerge::KeepMerge,
        ] {
            let options = MergeOptions {
                list_merge,
                ..MergeOptions::default()
            };
            for name in [json!("a"), json!(null)] {
                for second in [1, 2] {
                    let first = json!({"name": name, "x": 1});
                    let duplicate = json!({"name": name, "x": second});
                    let expected = match list_merge {
                        ListMerge::Prepend | ListMerge::PrependUnique => {
                            json!({"items": [duplicate, first]})
                        }
                        _ => json!({"items": [first, duplicate]}),
                    };
                    check(
                        json!({"items": [{"name": name, "x": 0}]}),
                        json!({"items": [first, duplicate]}),
                        options,
                        expected,
                    );
                }
            }
        }
    }

    #[test]
    fn duplicate_incoming_matches_reach_validation_with_both_locations() {
        use validation::StoreValidate as _;

        let store = Store::from_json(
            &json!({"eos_config": {"type": "dict", "keys": {
                "items": {"type": "list", "primary_key": "name", "items": {"type": "dict", "keys": {
                    "name": {"type": "str"}, "x": {"type": "int"}
                }}}
            }}})
            .to_string(),
        )
        .unwrap();
        let schema = StoreSchema::new(&store, SchemaName::EosConfig).unwrap();
        let base = yaml("items: [{name: a, x: 0}]", "base");
        for text in [
            "items: [{name: a, x: 1}, {name: a, x: 2}]",
            "items: [{name: a, x: 1}, {name: a, x: 1}]",
        ] {
            let next = yaml(text, "next");
            let next_items = next.get("items").unwrap().as_sequence().unwrap();
            let expected_spans: Vec<_> = next_items
                .iter()
                .map(|item| item.get("name").unwrap().source_span().unwrap())
                .collect();
            for list_merge in [
                ListMerge::Append,
                ListMerge::AppendUnique,
                ListMerge::Prepend,
                ListMerge::PrependUnique,
                ListMerge::KeepMerge,
            ] {
                let options = MergeOptions {
                    list_merge,
                    ..MergeOptions::default()
                };
                let merged = merge_borrowed(&base, [&next], &schema, options).unwrap();
                let result = store
                    .validate_value(&merged, SchemaName::EosConfig, None)
                    .unwrap();
                assert_eq!(result.result.errors.len(), 2, "{list_merge:?}: {text}");
                for span in &expected_spans {
                    assert!(
                        result.result.errors.iter().any(|error| {
                            error.source.as_deref() == Some("next")
                                && error.span.as_ref() == Some(span)
                        }),
                        "missing duplicate location for {list_merge:?}: {text}"
                    );
                }
            }
        }
    }

    #[test]
    fn scalar_conflicts_and_type_changes_follow_same_key_strategy() {
        for (strategy, expected) in [
            (
                SameKeyStrategy::Override,
                json!({"scalar": 2, "null": 3, "map": [4]}),
            ),
            (
                SameKeyStrategy::UseExisting,
                json!({"scalar": 1, "null": null, "map": {"old": true}}),
            ),
        ] {
            check(
                json!({"scalar": 1, "null": null, "map": {"old": true}}),
                json!({"scalar": 2, "null": 3, "map": [4]}),
                MergeOptions {
                    same_key_strategy: strategy,
                    ..MergeOptions::default()
                },
                expected,
            );
        }
        // An explicit list replacement is independent of the scalar conflict strategy.
        check(
            json!({"items": [{"name": "a", "old": true}]}),
            json!({"items": [{"name": "b"}]}),
            MergeOptions {
                list_merge: ListMerge::Replace,
                same_key_strategy: SameKeyStrategy::UseExisting,
                ..MergeOptions::default()
            },
            json!({"items": [{"name": "b"}]}),
        );
        let options = MergeOptions {
            same_key_strategy: SameKeyStrategy::MustMatch,
            ..MergeOptions::default()
        };
        let error = merge(
            json!({"outer": {"value": 1}}),
            [json!({"outer": {"value": 2}})],
            &NoSchema,
            options,
        )
        .unwrap_err();
        assert!(matches!(error, MergeError::Conflict { path } if path == ["outer", "value"]));
        check(
            json!({"scalar": 1}),
            json!({"scalar": 1}),
            options,
            json!({"scalar": 1}),
        );
    }

    #[test]
    fn schema_less_roots_and_multiple_inputs_are_supported() {
        assert_eq!(
            merge(
                json!({"a": 1}),
                [json!({"a": 2}), json!({"b": 3})],
                &NoSchema,
                MergeOptions::default()
            )
            .unwrap(),
            json!({"a": 2, "b": 3})
        );
        assert_eq!(
            merge(json!([1]), [json!([2])], &NoSchema, MergeOptions::default()).unwrap(),
            json!([1, 2])
        );
        assert_eq!(
            merge(
                json!(null),
                [json!({"a": 1})],
                &NoSchema,
                MergeOptions::default()
            )
            .unwrap(),
            json!({"a": 1})
        );
        assert_eq!(
            merge(
                json!({"a": 1}),
                [json!([2])],
                &NoSchema,
                MergeOptions {
                    mode: MergeMode::Shallow,
                    ..MergeOptions::default()
                }
            )
            .unwrap(),
            json!([2])
        );
    }

    #[test]
    fn keep_without_primary_key_preserves_borrowed_and_shared_lists() {
        struct FailingSchema;
        impl schema_merge::MergeSchema for FailingSchema {
            fn primary_key(
                &self,
                _path: &[String],
            ) -> Result<Option<&str>, avdschema::SchemaPathError> {
                Err(avdschema::SchemaPathError::InvalidTraversal)
            }
        }
        let base = yaml("- # original item\n  1\n", "base");
        let next = yaml("- 2\n", "next");
        let options = MergeOptions {
            list_merge: ListMerge::KeepMerge,
            ..MergeOptions::default()
        };
        let borrowed = merge_borrowed(&base, [&next], &NoSchema, options).unwrap();
        assert!(std::ptr::eq(
            borrowed.as_original().unwrap(),
            &raw const base
        ));

        let shared = merge_borrowed(&base, [&next], &NoSchema, MergeOptions::default()).unwrap();
        let retained = shared.clone();
        let kept = merge(shared, [MergedValue::new(&next)], &NoSchema, options).unwrap();
        let schema_merge::MergedSequence::Expanded(before) = retained.as_sequence().unwrap() else {
            panic!("expected expanded sequence");
        };
        let schema_merge::MergedSequence::Expanded(after) = kept.as_sequence().unwrap() else {
            panic!("expected expanded sequence");
        };
        assert!(std::ptr::eq(before, after));
        assert_eq!(kept.identity(), retained.identity());
        assert_eq!(kept.source(), retained.source());
        assert_eq!(kept.source_span(), retained.source_span());

        let unchanged = merge_borrowed(
            &base,
            [&next],
            &FailingSchema,
            MergeOptions {
                list_merge: ListMerge::Keep,
                ..options
            },
        )
        .unwrap();
        assert!(std::ptr::eq(
            unchanged.as_original().unwrap(),
            &raw const base
        ));
        let error = merge_borrowed(&base, [&next], &FailingSchema, options).unwrap_err();
        assert!(matches!(error, MergeError::Schema { path, .. } if path.is_empty()));
    }

    #[test]
    fn unknown_schema_paths_and_dynamic_keys_use_ordinary_lists() {
        check(
            json!({"node_type_keys": [{"key": "custom"}], "custom": {"items": [{"name": "a", "old": true}]}}),
            json!({"custom": {"items": [{"name": "a", "new": true}]}}),
            MergeOptions::default(),
            json!({"node_type_keys": [{"key": "custom"}], "custom": {"items": [{"name": "a", "old": true}, {"name": "a", "new": true}]}}),
        );
        let store = store();
        assert!(StoreSchema::new(&store, SchemaName::CvDeploy).is_err());
        let schema = StoreSchema::new(&store, SchemaName::AvdDesign).unwrap();
        let error = merge(
            json!({"scalar": {"nested": []}}),
            [json!({"scalar": {"nested": [1]}})],
            &schema,
            MergeOptions::default(),
        )
        .unwrap_err();
        assert!(matches!(error, MergeError::Schema { path, .. } if path == ["scalar", "nested"]));
    }

    fn pair<'a>(node: &'a Node<'static>, key: &str) -> &'a MappingPair<'static> {
        // All fixtures below are parsed into owned nodes.
        match &node.value {
            YamlValue::Mapping(pairs) => pairs
                .iter()
                .find(|pair| matches!(&pair.key.value, YamlValue::String(name) if name == key))
                .unwrap(),
            _ => panic!("expected a mapping"),
        }
    }

    #[test]
    fn yaml_partial_merges_preserve_key_value_and_sequence_provenance() {
        let base = yaml(
            "interfaces:\n  - name: Ethernet1\n    description: old # base\n    mtu: 1500\n    tags: [old]\n",
            "base-fixture",
        );
        let next = yaml(
            "interfaces:\n  - name: Ethernet1\n    description: new # next\n    tags: [new]\n  - name: Ethernet2\n",
            "next-fixture",
        );
        let base_original = base.clone();
        let next_original = next.clone();
        let store = store();
        let merged = merge(
            base,
            [next],
            &StoreSchema::new(&store, SchemaName::AvdDesign).unwrap(),
            MergeOptions::default(),
        )
        .unwrap();
        assert_eq!(merged.source, base_original.source);
        assert_eq!(merged.span, base_original.span);
        let YamlValue::Sequence(items) = &merged.get("interfaces").unwrap().value else {
            panic!("expected list")
        };
        let YamlValue::Sequence(base_items) = &base_original.get("interfaces").unwrap().value
        else {
            panic!("expected list")
        };
        let YamlValue::Sequence(next_items) = &next_original.get("interfaces").unwrap().value
        else {
            panic!("expected list")
        };
        assert_eq!(items[0].item_span, base_items[0].item_span);
        assert_eq!(
            pair(&items[0].node, "mtu"),
            pair(&base_items[0].node, "mtu")
        );
        assert_eq!(
            pair(&items[0].node, "description"),
            pair(&next_items[0].node, "description")
        );
        assert_eq!(items[1], next_items[1]);
        let YamlValue::Sequence(tags) = &items[0].get("tags").unwrap().value else {
            panic!("expected tags")
        };
        assert_eq!(tags[0].source.as_deref(), Some("base-fixture"));
        assert_eq!(tags[1].source.as_deref(), Some("next-fixture"));
        assert!(Arc::ptr_eq(
            tags[0].source.as_ref().unwrap(),
            base_original.source.as_ref().unwrap()
        ));
        assert!(Arc::ptr_eq(
            tags[1].source.as_ref().unwrap(),
            next_original.source.as_ref().unwrap()
        ));
        assert_eq!(
            pair(&merged, "interfaces").key,
            pair(&next_original, "interfaces").key
        );
        assert_eq!(
            merged.get("interfaces").unwrap().source.as_deref(),
            Some("base-fixture")
        );
    }

    #[test]
    fn yaml_replacement_keeps_incoming_node_metadata() {
        let base = yaml("interfaces: [{name: Ethernet1}]\n", "base");
        let next = yaml(
            "interfaces: # next header\n  - name: Ethernet2 # next comment\n",
            "next",
        );
        for options in [
            MergeOptions {
                mode: MergeMode::Shallow,
                ..MergeOptions::default()
            },
            MergeOptions {
                list_merge: ListMerge::Replace,
                ..MergeOptions::default()
            },
        ] {
            let merged = merge(base.clone(), [next.clone()], &NoSchema, options).unwrap();
            assert_eq!(pair(&merged, "interfaces"), pair(&next, "interfaces"));
        }
        let scalar_next = yaml("interfaces: scalar # replacing list\n", "next");
        let merged = merge(
            base,
            [scalar_next.clone()],
            &NoSchema,
            MergeOptions::default(),
        )
        .unwrap();
        assert_eq!(
            pair(&merged, "interfaces"),
            pair(&scalar_next, "interfaces")
        );
    }

    #[test]
    fn yaml_unique_strategies_ignore_metadata_and_retain_the_chosen_item() {
        let base = yaml("values:\n  - &old {a: 1, b: 2} # old\n", "base");
        let next = yaml("values:\n  - {b: 2, a: 1} # new\n", "next");
        assert_eq!(base.identity(), next.identity());
        for (strategy, chosen) in [
            (ListMerge::AppendUnique, &base),
            (ListMerge::PrependUnique, &next),
        ] {
            let merged = merge(
                base.clone(),
                [next.clone()],
                &NoSchema,
                MergeOptions {
                    list_merge: strategy,
                    ..MergeOptions::default()
                },
            )
            .unwrap();
            assert_eq!(
                merged.get("values").unwrap().value,
                chosen.get("values").unwrap().value
            );
        }
    }

    #[test]
    fn yaml_duplicate_mapping_keys_and_nonstring_keys_are_retained() {
        let base = yaml("duplicate: {old: true}\n1: {old: true}\n", "base");
        let next = yaml(
            "duplicate: first\nduplicate: second\n1: {new: true}\nnull: ignored\n? [one, two]\n: ignored\n",
            "next",
        );
        let borrowed = merge_borrowed(&base, [&next], &NoSchema, MergeOptions::default()).unwrap();
        let feedback = borrowed.to_feedback_value();
        let identity = borrowed.identity();
        let merged = merge(base, [next], &NoSchema, MergeOptions::default()).unwrap();
        assert_eq!(feedback, merged.to_feedback_value());
        assert_eq!(identity, merged.identity());
        let YamlValue::Mapping(pairs) = merged.value else {
            panic!("expected mapping")
        };
        assert_eq!(pairs.len(), 6);
        assert_eq!(
            serde_json::to_value(&pairs[1].value.value).unwrap(),
            json!({"old": true, "new": true})
        );
        assert_eq!(pairs[2].key.source.as_deref(), Some("next"));
        assert_eq!(pairs[3].key.source.as_deref(), Some("next"));
    }

    fn check_yaml_key_merge(base_key: &str, next_key: &str, matching: bool) {
        use schema_merge::MergeableEntry as _;
        let base = yaml(
            &format!("_metadata:\n  ? {base_key}\n  : {{old: true}}\n"),
            "base",
        );
        let next = yaml(
            &format!("_metadata:\n  ? {next_key}\n  : {{new: true}}\n"),
            "next",
        );
        let borrowed = merge_borrowed(&base, [&next], &NoSchema, MergeOptions::default()).unwrap();
        let owned = merge(
            base.clone(),
            [next.clone()],
            &NoSchema,
            MergeOptions::default(),
        )
        .unwrap();
        let YamlValue::Mapping(base_pairs) = &base.get("_metadata").unwrap().value else {
            panic!("expected base mapping");
        };
        let YamlValue::Mapping(next_pairs) = &next.get("_metadata").unwrap().value else {
            panic!("expected next mapping");
        };
        let YamlValue::Mapping(owned_pairs) = &owned.get("_metadata").unwrap().value else {
            panic!("expected merged mapping");
        };
        let expected_pairs = if matching {
            vec![&next_pairs[0]]
        } else {
            vec![&base_pairs[0], &next_pairs[0]]
        };
        assert_eq!(
            owned_pairs.len(),
            expected_pairs.len(),
            "{base_key} vs {next_key}"
        );
        let metadata = borrowed.get("_metadata").unwrap();
        let mapping = metadata.as_mapping().unwrap();
        let schema_merge::MergedMapping::Expanded(borrowed_entries) = mapping else {
            panic!("expected expanded mapping");
        };
        assert_eq!(
            borrowed_entries.len(),
            expected_pairs.len(),
            "{base_key} vs {next_key}"
        );
        for (index, ((actual, expected), borrowed_pair)) in owned_pairs
            .iter()
            .zip(expected_pairs)
            .zip(mapping.iter())
            .enumerate()
        {
            // Keep the actual typed key and its provenance, including nested key nodes.
            assert_eq!(actual.key, expected.key);
            assert_eq!(
                borrowed_entries[index].key(),
                schema_merge::MergeableEntry::key(actual)
            );
            assert_eq!(borrowed_pair.key_source(), expected.key.source.as_deref());
            assert_eq!(borrowed_pair.key_span(), expected.key.source_span());
            let expected_value = if matching {
                json!({"old": true, "new": true}).to_feedback_value()
            } else {
                expected.value.to_feedback_value()
            };
            assert_eq!(actual.value.to_feedback_value(), expected_value);
            assert_eq!(borrowed_pair.value().to_feedback_value(), expected_value);
        }
        assert_eq!(borrowed.identity(), owned.identity());
    }

    #[test]
    fn yaml_mapping_keys_preserve_types_recursively() {
        for (base_key, next_key) in [
            ("true", "1"),
            ("false", "0"),
            ("1", "1.0"),
            ("0", "-0.0"),
            ("0.0", "'0.0'"),
            ("true", "'true'"),
            ("1", "'1'"),
            ("null", "'null'"),
            ("[true]", "[1]"),
            ("[[1]]", "[[1.0]]"),
            ("[0]", "[-0.0]"),
            ("{true: value}", "{1: value}"),
            ("{kind: true}", "{kind: 1}"),
            ("[{kind: [1]}]", "[{kind: [1.0]}]"),
            ("[one, two]", "[two, one]"),
        ] {
            check_yaml_key_merge(base_key, next_key, false);
        }
        for (base_key, next_key) in [
            ("true", "true"),
            ("1", "0x1"),
            ("-0.0", "0.0"),
            ("0.0", "-0.0"),
            ("[-0.0]", "[0.0]"),
            ("{-0.0: value}", "{0.0: value}"),
            ("{kind: [-0.0]}", "{kind: [0.0]}"),
            ("[true, {id: 1.0}]", "[true, {id: 1.0}]"),
            ("{kind: [true], id: 1}", "{id: 1, kind: [true]}"),
        ] {
            check_yaml_key_merge(base_key, next_key, true);
        }
    }

    #[test]
    fn numeric_identity_matches_python_without_rounding_large_integers() {
        check(
            json!({"plain": [1, 2, 9_007_199_254_740_993_u64]}),
            json!({"plain": [true, 2.0, 9_007_199_254_740_992.0]}),
            MergeOptions {
                list_merge: ListMerge::AppendUnique,
                ..MergeOptions::default()
            },
            json!({"plain": [1, 2, 9_007_199_254_740_993_u64, 9_007_199_254_740_992.0]}),
        );
    }

    #[test]
    fn merged_validation_errors_retain_each_fragments_source_and_span() {
        use validation::StoreValidate as _;
        use validation::feedback::SourceSpan;

        let store = Store::from_json(&json!({"eos_config": {"type": "dict"}, "avd_design": {"type": "dict", "keys": {
            "interfaces": {"type": "list", "primary_key": "name", "items": {"type": "dict", "keys": {
                "name": {"type": "str"},
                "old": {"type": "int", "min": 0},
                "updated": {"type": "int", "min": 0},
                "new": {"type": "int", "min": 0}
            }}}
        }}}).to_string()).unwrap();
        let base = yaml(
            "interfaces:\n  - name: Ethernet1\n    old: -1\n    updated: -2\n",
            "base-fixture",
        );
        let next = yaml(
            "interfaces:\n  - name: Ethernet1\n    updated: -3\n    new: -4\n",
            "next-fixture",
        );
        let YamlValue::Sequence(base_items) = &base.get("interfaces").unwrap().value else {
            panic!("expected list")
        };
        let YamlValue::Sequence(next_items) = &next.get("interfaces").unwrap().value else {
            panic!("expected list")
        };
        let spans = [
            (
                "old",
                "base-fixture",
                base_items[0].get("old").unwrap().span,
            ),
            (
                "updated",
                "next-fixture",
                next_items[0].get("updated").unwrap().span,
            ),
            (
                "new",
                "next-fixture",
                next_items[0].get("new").unwrap().span,
            ),
        ];
        let borrowed = merge_borrowed(
            &base,
            [&next],
            &StoreSchema::new(&store, SchemaName::AvdDesign).unwrap(),
            MergeOptions::default(),
        )
        .unwrap();
        let config = validation::Configuration {
            return_coerced_data: true,
            ..Default::default()
        };
        let borrowed_result = store
            .validate_value(&borrowed, SchemaName::AvdDesign, Some(&config))
            .unwrap();
        let merged = merge(
            base.clone(),
            [next.clone()],
            &StoreSchema::new(&store, SchemaName::AvdDesign).unwrap(),
            MergeOptions::default(),
        )
        .unwrap();
        let owned_result = store
            .validate_value(&merged, SchemaName::AvdDesign, Some(&config))
            .unwrap();
        assert_eq!(borrowed_result.result.errors, owned_result.result.errors);
        assert_eq!(
            borrowed_result.result.warnings,
            owned_result.result.warnings
        );
        assert_eq!(borrowed_result.result.infos, owned_result.result.infos);
        assert_eq!(
            borrowed_result
                .coerced
                .as_ref()
                .map(schema_merge::MergeableValue::identity),
            owned_result
                .coerced
                .as_ref()
                .map(schema_merge::MergeableValue::identity)
        );
        let result = borrowed_result.result;
        assert_eq!(result.errors.len(), 3);
        for (key, source, span) in spans {
            let error = result
                .errors
                .iter()
                .find(|error| error.path.to_string() == format!("interfaces[0].{key}"))
                .unwrap();
            assert_eq!(error.source.as_deref(), Some(source));
            assert_eq!(
                error.span,
                Some(SourceSpan {
                    start: span.start_usize(),
                    end: span.end_usize()
                })
            );
        }
    }

    #[test]
    fn avd_acl_fixture_merges_nested_schema_primary_keys() {
        // Fixtures from aristanetworks/avd, commit 5af3f292dd6acba5bf1b1a42a6225c4d48f49353,
        // python-avd/tests/pyavd/utils/merge (Apache-2.0).
        let store = Store::from_json(&json!({"eos_config": {"type": "dict", "keys": {
            "access_lists": {"type": "list", "primary_key": "name", "items": {"type": "dict", "keys": {
                "sequence_numbers": {"type": "list", "primary_key": "sequence", "items": {"type": "dict"}}
            }}}
        }}}).to_string()).unwrap();
        let base = yaml(include_str!("fixtures/acl1.yml"), "acl1");
        let next = yaml(include_str!("fixtures/acl2.yml"), "acl2");
        let expected = yaml(include_str!("fixtures/acl_merged.yml"), "expected");
        let schema = StoreSchema::new(&store, SchemaName::EosConfig).unwrap();
        let json_base = serde_json::to_value(&base.value).unwrap();
        let json_next = serde_json::to_value(&next.value).unwrap();
        let merged = merge(base, [next], &schema, MergeOptions::default()).unwrap();
        assert_eq!(merged.identity(), expected.identity());
        assert_eq!(
            merge(json_base, [json_next], &schema, MergeOptions::default()).unwrap(),
            serde_json::to_value(&expected.value).unwrap()
        );
    }

    #[test]
    fn json_negative_zero_has_the_same_identity_as_zero() {
        let base: Value = serde_json::from_str(r#"{"values": [-0]}"#).unwrap();
        let next: Value = serde_json::from_str(r#"{"values": [0]}"#).unwrap();
        let options = MergeOptions {
            list_merge: ListMerge::AppendUnique,
            ..MergeOptions::default()
        };
        let merged_json = merge(base.clone(), [next.clone()], &NoSchema, options).unwrap();
        assert_eq!(merged_json, base);
        let merged_yaml = merge(
            yaml(&base.to_string(), "base"),
            [yaml(&next.to_string(), "next")],
            &NoSchema,
            options,
        )
        .unwrap();
        assert_eq!(merged_yaml.identity(), base.identity());
    }

    #[test]
    fn borrowed_subtrees_are_shared_and_replacement_lists_stay_borrowed() {
        let base = json!({"settings": {"mtu": 1500, "description": "old"}, "untouched": [{"nested": [1, 2]}]});
        let next = json!({"settings": {"description": "new"}});
        let merged = merge_borrowed(&base, [&next], &NoSchema, MergeOptions::default()).unwrap();
        assert!(std::ptr::eq(
            merged.get("untouched").unwrap().as_original().unwrap(),
            &raw const base["untouched"]
        ));
        let settings = merged.get("settings").unwrap();
        assert!(settings.as_original().is_none());
        assert!(std::ptr::eq(
            settings.get("mtu").unwrap().as_original().unwrap(),
            &raw const base["settings"]["mtu"]
        ));
        assert!(std::ptr::eq(
            settings.get("description").unwrap().as_original().unwrap(),
            &raw const next["settings"]["description"]
        ));

        let old_list = json!([{"large": [1, 2, 3]}]);
        let new_list = json!([{"new": [4, 5, 6]}]);
        let replaced = merge_borrowed(
            &old_list,
            [&new_list],
            &NoSchema,
            MergeOptions {
                list_merge: ListMerge::Replace,
                ..MergeOptions::default()
            },
        )
        .unwrap();
        assert!(std::ptr::eq(
            replaced.as_original().unwrap(),
            &raw const new_list
        ));
        let unchanged = merge_borrowed(&base, [], &NoSchema, MergeOptions::default()).unwrap();
        assert!(std::ptr::eq(
            unchanged.as_original().unwrap(),
            &raw const base
        ));
    }

    fn shares_container_storage<'input, V: schema_merge::MergeBackend>(
        left: &MergedValue<'input, V>,
        right: &MergedValue<'input, V>,
    ) -> bool {
        match (left.as_mapping(), right.as_mapping()) {
            (
                Some(schema_merge::MergedMapping::Expanded(left_entries)),
                Some(schema_merge::MergedMapping::Expanded(right_entries)),
            ) => std::ptr::eq(left_entries, right_entries),
            _ => match (left.as_sequence(), right.as_sequence()) {
                (
                    Some(schema_merge::MergedSequence::Expanded(left_entries)),
                    Some(schema_merge::MergedSequence::Expanded(right_entries)),
                ) => std::ptr::eq(left_entries, right_entries),
                _ => panic!("Expected two expanded containers"),
            },
        }
    }

    fn check_shared_fork<V: schema_merge::MergeBackend>(base: &V, next: &V, patch: &V) {
        let store = store();
        let schema = StoreSchema::new(&store, SchemaName::AvdDesign).unwrap();
        let options = MergeOptions::default();
        let template = merge_borrowed(base, [next], &schema, options).unwrap();
        let original = template.to_feedback_value();
        let cloned = template.clone_to_coerced();
        assert!(shares_container_storage(&template, &cloned));
        let fork = merge(cloned, [MergedValue::new(patch)], &schema, options).unwrap();
        assert!(!shares_container_storage(&template, &fork));
        assert_eq!(template.to_feedback_value(), original);
        assert_eq!(
            fork.to_feedback_value(),
            json!({"shared": {"a": 1, "b": 2}, "items": [
                {"name": "a", "keep": true, "old": 1, "new": 2},
                {"name": "b", "keep": true, "old": 1},
                {"name": "c"}
            ]})
            .to_feedback_value(),
        );
        assert!(shares_container_storage(
            &template.get("shared").unwrap(),
            &fork.get("shared").unwrap(),
        ));
        let old_items = template.get("items").unwrap();
        let new_items = fork.get("items").unwrap();
        assert!(!shares_container_storage(&old_items, &new_items));
        let old_sequence = old_items.as_sequence().unwrap();
        let new_sequence = new_items.as_sequence().unwrap();
        let mut old_iter = old_sequence.iter();
        let mut new_iter = new_sequence.iter();
        let old_first = old_iter.next().unwrap().value();
        let new_first = new_iter.next().unwrap().value();
        assert!(!shares_container_storage(&old_first, &new_first));
        assert!(shares_container_storage(
            &old_iter.next().unwrap().value(),
            &new_iter.next().unwrap().value(),
        ));
        let old_value = old_first.get("old").unwrap();
        let fork_old_value = new_first.get("old").unwrap();
        assert_eq!(old_value.source(), fork_old_value.source());
        assert_eq!(old_value.source_span(), fork_old_value.source_span());
        let patched_value = new_first.get("new").unwrap();
        assert_eq!(patched_value.source(), patch.source());
    }

    #[test]
    fn cloned_merge_results_share_untouched_expanded_containers() {
        let base = json!({"shared": {"a": 1}, "items": [
            {"name": "a", "keep": true}, {"name": "b", "keep": true}
        ]});
        let next = json!({"shared": {"b": 2}, "items": [
            {"name": "a", "old": 1}, {"name": "b", "old": 1}
        ]});
        let patch = json!({"items": [{"name": "a", "new": 2}, {"name": "c"}]});
        check_shared_fork(&base, &next, &patch);
        check_shared_fork(
            &yaml(&base.to_string(), "base"),
            &yaml(&next.to_string(), "next"),
            &yaml(&patch.to_string(), "patch"),
        );
    }

    fn check_empty_mapping<V: schema_merge::MergeBackend>(base: &V, next: &V, empty: &V) {
        for mode in [MergeMode::Deep, MergeMode::Shallow] {
            let options = MergeOptions {
                mode,
                ..MergeOptions::default()
            };
            let borrowed = merge_borrowed(base, [empty], &NoSchema, options).unwrap();
            assert!(std::ptr::eq(borrowed.as_original().unwrap(), base));
            let shared = merge_borrowed(base, [next], &NoSchema, options).unwrap();
            let snapshot = shared.clone();
            let unchanged = merge(shared, [MergedValue::new(empty)], &NoSchema, options).unwrap();
            assert!(shares_container_storage(&snapshot, &unchanged));
            assert_eq!(unchanged.identity(), snapshot.identity());
            assert_eq!(unchanged.source(), snapshot.source());
            assert_eq!(unchanged.source_span(), snapshot.source_span());
            match (
                snapshot.contributing_locations(),
                unchanged.contributing_locations(),
            ) {
                (Some(before), Some(after)) => assert!(Arc::ptr_eq(before, after)),
                (None, None) => (),
                _ => panic!("empty mapping changed contributions"),
            }
            let owned = merge(base.clone(), [empty.clone()], &NoSchema, options).unwrap();
            assert_eq!(owned.identity(), base.identity());
        }
    }

    #[test]
    fn empty_mappings_preserve_borrowed_and_shared_storage() {
        check_empty_mapping(
            &json!({"value": {"old": true}}),
            &json!({"value": {"new": true}}),
            &json!({}),
        );
        check_empty_mapping(
            &yaml("value: {old: true}", "base"),
            &yaml("value: {new: true}", "next"),
            &yaml("{}", "empty"),
        );
    }

    #[test]
    fn cloned_generated_scalars_share_storage_and_retain_provenance() {
        let original = yaml("UPLINK", "fixture");
        let generated = MergedValue::new(&original).coerce_str("uplink".into());
        assert!(generated.as_original().is_none());
        let cloned = generated.clone_to_coerced();
        assert!(std::ptr::eq(
            generated.as_str().unwrap().as_ptr(),
            cloned.as_str().unwrap().as_ptr(),
        ));
        assert_eq!(cloned.source_span(), original.source_span());
        assert!(Arc::ptr_eq(
            cloned.source().unwrap(),
            original.source().unwrap()
        ));
        drop(generated);
        assert_eq!(cloned.as_str().unwrap(), "uplink");
        let generated_json = MergedValue::from_scalar(json!("generated")).unwrap();
        let cloned_json = generated_json.clone();
        assert!(std::ptr::eq(
            generated_json.as_str().unwrap().as_ptr(),
            cloned_json.as_str().unwrap().as_ptr(),
        ));
    }

    #[test]
    fn merged_results_can_be_reused_and_borrow_nonstatic_yaml() {
        use std::borrow::Cow;
        let text = String::from("borrowed text");
        let scalar = Node::new(
            YamlValue::String(Cow::Borrowed(text.as_str())),
            yaml_parser::Span::default(),
            None,
        );
        let empty = yaml("{}", "base");
        let next = Node::new(
            YamlValue::Mapping(vec![MappingPair::new(
                yaml_parser::Span::default(),
                Node::new(
                    YamlValue::String(Cow::Borrowed("value")),
                    yaml_parser::Span::default(),
                    None,
                ),
                scalar,
            )]),
            yaml_parser::Span::default(),
            None,
        );
        let merged = merge_borrowed(&empty, [&next], &NoSchema, MergeOptions::default()).unwrap();
        let extra = yaml("other: true", "extra");
        let continued = merge(
            merged.clone(),
            [MergedValue::new(&extra)],
            &NoSchema,
            MergeOptions::default(),
        )
        .unwrap();
        assert_eq!(
            merged.to_feedback_value(),
            json!({"value": "borrowed text"}).to_feedback_value()
        );
        assert_eq!(
            continued.to_feedback_value(),
            json!({"value": "borrowed text", "other": true}).to_feedback_value()
        );
        assert!(std::ptr::eq(
            continued.get("value").unwrap().as_str().unwrap().as_ptr(),
            text.as_ptr()
        ));
        assert_eq!(
            MergedValue::from_scalar(json!(42))
                .unwrap()
                .to_feedback_value(),
            json!(42).to_feedback_value()
        );
        assert!(MergedValue::from_scalar(json!([])).is_err());
    }

    #[test]
    fn borrowed_yaml_validation_matches_owned_for_duplicates_and_key_feedback() {
        use validation::StoreValidate as _;
        let store = Store::from_json(
            &json!({"eos_config": {"type": "dict"}, "avd_design": {"type": "dict", "keys": {
                "old": {"type": "int", "deprecation": {"warning": true, "new_key": "new"}},
                "new": {"type": "int"},
                "number": {"type": "int"}
            }}})
            .to_string(),
        )
        .unwrap();
        let base = yaml("old: 1\nnumber: 1\nnumber: 2\n", "base");
        let next = yaml("unexpected: 3\nnumber: 3\n", "next");
        let options = MergeOptions::default();
        let borrowed = merge_borrowed(&base, [&next], &NoSchema, options).unwrap();
        let config = validation::Configuration {
            return_coerced_data: true,
            ..Default::default()
        };
        let result = store
            .validate_value(&borrowed, SchemaName::AvdDesign, Some(&config))
            .unwrap();
        let owned = merge(base.clone(), [next.clone()], &NoSchema, options).unwrap();
        let expected = store
            .validate_value(&owned, SchemaName::AvdDesign, Some(&config))
            .unwrap();
        assert_eq!(result.result.errors, expected.result.errors);
        assert_eq!(result.result.warnings, expected.result.warnings);
        assert_eq!(result.result.infos, expected.result.infos);
        assert_eq!(
            result
                .coerced
                .as_ref()
                .map(schema_merge::MergeableValue::identity),
            expected
                .coerced
                .as_ref()
                .map(schema_merge::MergeableValue::identity)
        );
        assert_ne!(result.result.warnings, []);
        assert_ne!(result.result.errors, []);
        assert!(
            result
                .result
                .warnings
                .iter()
                .all(|warning| warning.source.as_deref() == Some("base") && warning.span.is_some())
        );
        assert!(
            result
                .result
                .errors
                .iter()
                .all(|error| error.source.is_some() && error.span.is_some())
        );
    }

    #[test]
    fn validation_resolves_dynamic_definitions_across_borrowed_and_expanded_views() {
        use validation::StoreValidate as _;
        let store = Store::from_json(&json!({"eos_config": {"type": "dict"}, "avd_design": {
            "type": "dict",
            "keys": {"node_type_keys": {"type": "list", "items": {"type": "dict", "keys": {"key": {"type": "str"}}}}},
            "dynamic_keys": {"node_type_keys.key": {"type": "int", "max": 10}}
        }}).to_string()).unwrap();
        let base = yaml("node_type_keys: [{key: first}]\nfirst: 20\n", "base");
        let next = yaml("node_type_keys: [{key: second}]\nsecond: 30\n", "next");
        // Dynamic merge schemas remain unsupported; this exercises validation's
        // schema-data navigation after ordinary fragment assembly.
        let merged = merge_borrowed(&base, [&next], &NoSchema, MergeOptions::default()).unwrap();
        let result = store
            .validate_value(&merged, SchemaName::AvdDesign, None)
            .unwrap();
        assert_eq!(result.result.errors.len(), 2);
        assert!(
            result
                .result
                .errors
                .iter()
                .any(|error| error.path.to_string() == "first"
                    && error.source.as_deref() == Some("base"))
        );
        assert!(
            result
                .result
                .errors
                .iter()
                .any(|error| error.path.to_string() == "second"
                    && error.source.as_deref() == Some("next"))
        );

        let json_base = serde_json::to_value(&base.value).unwrap();
        let json_next = serde_json::to_value(&next.value).unwrap();
        let json_merged =
            merge_borrowed(&json_base, [&json_next], &NoSchema, MergeOptions::default()).unwrap();
        let json_result = store
            .validate_value(&json_merged, SchemaName::AvdDesign, None)
            .unwrap();
        assert_eq!(json_result.result.errors.len(), 2);
        assert!(
            json_result
                .result
                .errors
                .iter()
                .all(|error| error.source.is_none() && error.span.is_none())
        );
    }

    fn coercion_fragments() -> (Store, Node<'static>, Node<'static>) {
        let store = Store::from_json(&json!({"eos_config": {"type": "dict"}, "avd_design": {"type": "dict", "allow_other_keys": true, "keys": {
            "settings": {"type": "dict", "keys": {
                "keep": {"type": "str"}, "number": {"type": "int"},
                "flag": {"type": "bool"}, "nullable": {"type": "str"},
                "converted": {"type": "int"}, "lower": {"type": "str", "convert_to_lower_case": true},
                "stringify": {"type": "str"}, "integral": {"type": "int"}, "extra": {"type": "str"}
            }},
            "items": {"type": "list", "primary_key": "name", "items": {"type": "dict", "keys": {
                "name": {"type": "str"}, "keep": {"type": "str"}, "number": {"type": "int"}
            }}}
        }}}).to_string()).unwrap();
        let base = yaml(
            "settings:\n  keep: unchanged\n  number: 7\n  flag: true\n  nullable: null\n  converted: \"42\"\n  lower: HELLO\n  stringify: 123\n  integral: 1.0\npassthrough: {nested: [a, b]}\nitems:\n  - name: a\n    keep: original\n    number: \"12\"\n",
            "base",
        );
        let next = yaml(
            "settings: {extra: untouched}\nitems:\n  - name: a\n    number: \"13\"\n  - name: b\n    keep: appended\n",
            "next",
        );
        (store, base, next)
    }

    #[test]
    fn coerced_merged_output_borrows_unchanged_values_and_owns_conversions() {
        use validation::StoreValidate as _;
        let (store, base, next) = coercion_fragments();
        let options = MergeOptions::default();
        let schema = StoreSchema::new(&store, SchemaName::AvdDesign).unwrap();
        let config = validation::Configuration {
            return_coerced_data: true,
            return_coercion_infos: true,
            ..Default::default()
        };
        let result = {
            let merged = merge_borrowed(&base, [&next], &schema, options).unwrap();
            store
                .validate_value(&merged, SchemaName::AvdDesign, Some(&config))
                .unwrap()
        };
        // The result borrows fragment storage, never the temporary merged wrappers.
        assert_eq!(result.result.errors, []);
        assert_eq!(result.result.infos.len(), 5);
        assert!(
            result
                .result
                .infos
                .iter()
                .all(|info| info.source.is_some() && info.span.is_some())
        );
        let coerced = result.coerced.unwrap();
        let expected = json!({"settings": {
            "keep": "unchanged", "number": 7, "flag": true, "nullable": null,
            "converted": 42, "lower": "hello", "stringify": "123", "integral": 1, "extra": "untouched"
        }, "passthrough": {"nested": ["a", "b"]}, "items": [
            {"name": "a", "keep": "original", "number": 13}, {"name": "b", "keep": "appended"}
        ]});
        assert_eq!(coerced.to_feedback_value(), expected.to_feedback_value());
        let settings = coerced.get("settings").unwrap();
        let base_settings = base.get("settings").unwrap();
        for key in ["keep", "number", "flag", "nullable"] {
            assert!(std::ptr::eq(
                settings.get(key).unwrap().as_original().unwrap(),
                base_settings.get(key).unwrap()
            ));
        }
        assert!(std::ptr::eq(
            settings.get("extra").unwrap().as_original().unwrap(),
            next.get("settings").unwrap().get("extra").unwrap()
        ));
        assert!(std::ptr::eq(
            coerced.get("passthrough").unwrap().as_original().unwrap(),
            base.get("passthrough").unwrap()
        ));
        for key in ["converted", "lower", "stringify", "integral"] {
            let value = settings.get(key).unwrap();
            let original = base_settings.get(key).unwrap();
            assert!(value.as_original().is_none());
            assert_eq!(value.source_span(), original.source_span());
            assert!(Arc::ptr_eq(
                value.source().unwrap(),
                original.source.as_ref().unwrap()
            ));
        }
        let json_base = serde_json::to_value(&base.value).unwrap();
        let json_next = serde_json::to_value(&next.value).unwrap();
        let json_coerced = {
            let merged = merge_borrowed(&json_base, [&json_next], &schema, options).unwrap();
            let json_result = store
                .validate_value(&merged, SchemaName::AvdDesign, Some(&config))
                .unwrap();
            assert_eq!(json_result.result.errors, []);
            json_result.coerced.unwrap()
        };
        assert_eq!(
            json_coerced.to_feedback_value(),
            expected.to_feedback_value()
        );
        let json_settings = json_coerced.get("settings").unwrap();
        assert!(std::ptr::eq(
            json_settings.get("keep").unwrap().as_original().unwrap(),
            &raw const json_base["settings"]["keep"]
        ));
        assert!(
            json_settings
                .get("converted")
                .unwrap()
                .as_original()
                .is_none()
        );
        assert!(json_settings.get("converted").unwrap().source().is_none());
        assert!(
            json_settings
                .get("converted")
                .unwrap()
                .source_span()
                .is_none()
        );
    }

    #[test]
    fn coerced_mapping_keys_and_sequence_items_retain_fragment_metadata() {
        use validation::StoreValidate as _;
        let (store, base, next) = coercion_fragments();
        let schema = StoreSchema::new(&store, SchemaName::AvdDesign).unwrap();
        let merged = merge_borrowed(&base, [&next], &schema, MergeOptions::default()).unwrap();
        let config = validation::Configuration {
            return_coerced_data: true,
            ..Default::default()
        };
        let coerced = store
            .validate_value(&merged, SchemaName::AvdDesign, Some(&config))
            .unwrap()
            .coerced
            .unwrap();
        let settings = coerced.get("settings").unwrap();
        let base_settings = base.get("settings").unwrap();
        let key_pair = settings
            .as_mapping()
            .unwrap()
            .iter()
            .find(|pair| pair.schema_key().as_deref() == Some("converted"))
            .unwrap();
        let original_pair = pair(base_settings, "converted");
        assert_eq!(key_pair.key_span(), original_pair.key.source_span());
        assert_eq!(key_pair.key_source(), Some("base"));
        assert!(std::ptr::eq(
            key_pair.schema_key().unwrap().as_ptr(),
            original_pair.key.as_str().unwrap().as_ptr()
        ));
        let items_view = coerced.get("items").unwrap();
        let schema_merge::MergedSequence::Expanded(items) = items_view.as_sequence().unwrap()
        else {
            panic!("expected rebuilt items")
        };
        let YamlValue::Sequence(base_items) = &base.get("items").unwrap().value else {
            panic!("expected base items")
        };
        let YamlValue::Sequence(next_items) = &next.get("items").unwrap().value else {
            panic!("expected next items")
        };
        assert!(std::ptr::eq(
            items[0].original().unwrap(),
            &raw const base_items[0]
        ));
        assert!(std::ptr::eq(
            items[1].original().unwrap(),
            &raw const next_items[1]
        ));
        let number = schema_merge::MergeableItem::value(&items[0])
            .get("number")
            .unwrap();
        assert_eq!(number.source().unwrap().as_ref(), "next");
        assert_eq!(
            number.source_span(),
            next_items[0].get("number").unwrap().source_span()
        );
    }

    #[test]
    fn coerced_sequence_items_keep_metadata_when_filtered_and_reordered() {
        let base = yaml("- # first\n  1\n- # second\n  2\n- # third\n  3\n", "base");
        let next = yaml("- # fourth\n  4\n", "next");
        let base_items = base.as_sequence().unwrap();
        let next_items = next.as_sequence().unwrap();
        for expanded in [false, true] {
            let expected_last = if expanded {
                &next_items[0]
            } else {
                &base_items[2]
            };
            let output = {
                let merged = if expanded {
                    merge_borrowed(&base, [&next], &NoSchema, MergeOptions::default()).unwrap()
                } else {
                    MergedValue::new(&base)
                };
                let sequence = merged.as_sequence().unwrap();
                let mut items = sequence.iter();
                let first = items.next().unwrap();
                let last = items.last().unwrap();
                merged.coerce_sequence(vec![
                    last.coerced_item(last.value().coerce_int(30)),
                    first.coerced_item(first.value().coerce_int(10)),
                ])
            };
            let schema_merge::MergedSequence::Expanded(items) = output.as_sequence().unwrap()
            else {
                panic!("expected rebuilt items")
            };
            assert_eq!(items.len(), 2);
            for ((expected, value), item) in [(expected_last, 30), (&base_items[0], 10)]
                .into_iter()
                .zip(items)
            {
                let original = item.original().unwrap();
                // Borrow the whole original item: structural spans/comments are neither
                // lost nor copied onto a different item during reconstruction.
                assert!(std::ptr::eq(original, expected));
                assert!(original.header_comment.is_some());
                assert_ne!(original.item_span, original.node.span);
                let coerced = schema_merge::MergeableItem::value(item);
                assert_eq!(coerced.as_i64(), Some(value));
                assert_eq!(coerced.source(), expected.node.source.as_ref());
                assert_eq!(coerced.source_span(), expected.node.source_span());
            }
            // A second coercion retains the same origin through an expanded item view.
            let again = {
                let sequence = output.as_sequence().unwrap();
                let first = sequence.iter().next().unwrap();
                output.coerce_sequence(vec![first.coerced_item(first.value().coerce_int(300))])
            };
            drop(output);
            let schema_merge::MergedSequence::Expanded(recoerced_items) =
                again.as_sequence().unwrap()
            else {
                panic!("expected rebuilt items")
            };
            assert!(std::ptr::eq(
                recoerced_items[0].original().unwrap(),
                expected_last
            ));
            assert_eq!(again.to_feedback_value(), json!([300]).to_feedback_value());
        }
    }

    fn check_container_setter<V: schema_merge::MergeBackend>(base: &V, next: &V) {
        for expanded in [false, true] {
            let mut target = MergedValue::new(base);
            if expanded {
                if let Some(entries) = target.take_mapping() {
                    target.set_mapping(entries);
                } else if let Some(items) = target.take_sequence() {
                    target.set_sequence(items);
                }
            }
            let snapshot = target.clone();
            let mut incoming = MergedValue::new(next);
            if let Some(entries) = incoming.take_mapping() {
                target.set_mapping(entries);
            } else if let Some(items) = incoming.take_sequence() {
                target.set_sequence(items);
            } else {
                panic!("expected a container")
            }
            assert_eq!(target.to_feedback_value(), next.to_feedback_value());
            assert_eq!(snapshot.to_feedback_value(), base.to_feedback_value());
            assert_eq!(target.source(), base.source());
            assert_eq!(target.source_span(), base.source_span());
        }
    }

    #[test]
    fn container_setters_replace_borrowed_and_shared_expanded_contents() {
        check_container_setter(&json!({"old": 1}), &json!({"new": 2}));
        check_container_setter(&json!([1]), &json!([2, 3]));
        check_container_setter(&yaml("old: 1", "base"), &yaml("new: 2", "next"));
        check_container_setter(&yaml("- 1", "base"), &yaml("- 2\n- 3", "next"));
    }

    #[test]
    fn nonstring_keys_disable_schema_lookup_for_their_entire_subtree() {
        struct StringKeySchema;
        impl schema_merge::MergeSchema for StringKeySchema {
            fn primary_key(
                &self,
                path: &[String],
            ) -> Result<Option<&str>, avdschema::SchemaPathError> {
                // This is a real string key, not a schema path for non-string keys.
                if path == ["<non-string key>"] {
                    Ok(Some("name"))
                } else {
                    Err(avdschema::SchemaPathError::InvalidTraversal)
                }
            }
        }
        let base = yaml(
            "1: [{name: a, old: true}]\n2: {nested: [{name: a, old: true}]}\n'<non-string key>': [{name: a, old: true}]\n",
            "base",
        );
        let next = yaml(
            "1: [{name: a, new: true}]\n2: {nested: [{name: a, new: true}]}\n'<non-string key>': [{name: a, new: true}]\n",
            "next",
        );
        let expected = yaml(
            "1: [{name: a, old: true}, {name: a, new: true}]\n2: {nested: [{name: a, old: true}, {name: a, new: true}]}\n'<non-string key>': [{name: a, old: true, new: true}]\n",
            "expected",
        );
        let borrowed =
            merge_borrowed(&base, [&next], &StringKeySchema, MergeOptions::default()).unwrap();
        assert_eq!(borrowed.identity(), expected.identity());
        let owned = merge(base, [next], &StringKeySchema, MergeOptions::default()).unwrap();
        assert_eq!(owned.identity(), expected.identity());
    }

    #[test]
    fn borrowed_mapping_lookup_uses_the_first_matching_string_key() {
        use schema_data::SchemaDataMapping as _;
        use schema_data::SchemaDataValue as _;
        let input = yaml("1: ignored\n'1': first\n'1': second\n", "fixture");
        let merged = MergedValue::new(&input);
        let mapping = merged.as_mapping().unwrap();
        assert_eq!(mapping.get("1").unwrap().as_str().as_deref(), Some("first"));
        assert!(mapping.get("missing").is_none());
        let data = mapping.as_schema_data_mapping();
        assert_eq!(data.get("1").unwrap().as_str(), Some("first"));
        assert!(data.get("missing").is_none());
    }

    #[test]
    fn duplicate_key_feedback_matches_borrowed_and_expanded_mappings() {
        let input = yaml(
            "name: first\n1: first\n1: second\nnull: first\nnull: second\n? [x]\n: first\n? [x]\n: second\n'': first\n'': second\nname: second\n",
            "fixture",
        );
        let expected = input.as_mapping().unwrap().duplicate_keys();
        assert_eq!(expected.len(), 2);
        assert_eq!(expected[0].key, "name");
        assert_eq!(expected[1].key, "");
        let merged = MergedValue::new(&input);
        let mapping = merged.as_mapping().unwrap();
        assert_eq!(mapping.duplicate_keys(), expected);
        let expanded = merged.coerce_mapping(
            mapping
                .iter()
                .map(|pair| pair.coerced_item(pair.value().clone_to_coerced()))
                .collect(),
        );
        assert_eq!(expanded.as_mapping().unwrap().duplicate_keys(), expected);
    }

    #[test]
    fn generated_container_headers_outlive_their_scalar_wrapper() {
        let original = Node::new(
            YamlValue::Int(yaml_parser::Integer::I64(1)),
            yaml_parser::Span::new(10..11),
            Some("generated".into()),
        );
        let (mapping, sequence) = {
            let scalar = MergedValue::from_scalar(original).unwrap();
            (
                scalar.coerce_mapping(Vec::new()),
                scalar.coerce_sequence(vec![schema_merge::MergedItem::new(scalar.clone())]),
            )
        };
        assert_eq!(mapping.to_feedback_value(), json!({}).to_feedback_value());
        assert_eq!(sequence.to_feedback_value(), json!([1]).to_feedback_value());
        assert_eq!(mapping.source().unwrap().as_ref(), "generated");
        assert_eq!(sequence.source().unwrap().as_ref(), "generated");
        assert_eq!(
            mapping.source_span(),
            Some(validation::feedback::SourceSpan { start: 10, end: 11 })
        );
        let schema_merge::MergedSequence::Expanded(items) = sequence.as_sequence().unwrap() else {
            panic!("expected rebuilt items")
        };
        assert!(items[0].original().is_none());
    }

    #[test]
    fn shallow_conflict_strategies_apply_to_complete_root_values() {
        let base = json!({"hostname": "leaf1", "mtu": 1500, "nested": {"old": true}});
        let next = json!({"hostname": "leaf2", "added": true, "nested": {"new": true}});
        for (strategy, expected) in [
            (
                SameKeyStrategy::Override,
                json!({"hostname": "leaf2", "mtu": 1500, "added": true, "nested": {"new": true}}),
            ),
            (
                SameKeyStrategy::UseExisting,
                json!({"hostname": "leaf1", "mtu": 1500, "added": true, "nested": {"old": true}}),
            ),
        ] {
            check(
                base.clone(),
                next.clone(),
                MergeOptions {
                    mode: MergeMode::Shallow,
                    same_key_strategy: strategy,
                    ..MergeOptions::default()
                },
                expected,
            );
        }
        let options = MergeOptions {
            mode: MergeMode::Shallow,
            same_key_strategy: SameKeyStrategy::MustMatch,
            ..MergeOptions::default()
        };
        let error = merge(base.clone(), [next], &NoSchema, options).unwrap_err();
        assert!(matches!(error, MergeError::Conflict { path } if path == ["hostname"]));
        let same = json!({"hostname": "leaf1", "added": true});
        let expected =
            json!({"hostname": "leaf1", "mtu": 1500, "nested": {"old": true}, "added": true});
        check(base, same, options, expected);
        assert!(
            matches!(merge(json!([1]), [json!([2])], &NoSchema, options), Err(MergeError::Conflict { path }) if path.is_empty())
        );
    }

    #[test]
    fn collection_contributions_reach_validation_and_survive_coercion() {
        use validation::StoreValidate as _;
        use validation::feedback::SourceLocation;
        let store = Store::from_json(&json!({"eos_config": {"type": "dict"}, "avd_design": {"type": "dict", "keys": {
            "items": {"type": "list", "max_length": 3, "items": {"type": "int"}},
            "settings": {"type": "dict", "keys": {"required": {"type": "str", "required": true}}},
            "records": {"type": "list", "primary_key": "name", "unique_keys": ["settings"],
                "items": {"type": "dict", "keys": {
                    "name": {"type": "str"},
                    "settings": {"type": "dict", "keys": {
                        "old": {"type": "int"}, "new": {"type": "int"}
                    }}
                }}
            }
        }}}).to_string()).unwrap();
        let base = yaml(
            "items: [1, 2]\nsettings: {old: 1}\nrecords:\n  - {name: a, settings: {old: 1}}\n  - {name: b, settings: {old: 1}}\n",
            "base",
        );
        let next = yaml(
            "items: ['3', 4]\nsettings: {new: 2}\nrecords:\n  - {name: a, settings: {new: 2}}\n  - {name: b, settings: {new: 2}}\n",
            "next",
        );
        let schema = StoreSchema::new(&store, SchemaName::AvdDesign).unwrap();
        let merged = merge_borrowed(&base, [&next], &schema, MergeOptions::default()).unwrap();
        let location = |node: &Node<'_>| SourceLocation {
            source: node.source.clone(),
            span: node.source_span(),
        };
        for key in ["items", "settings"] {
            let value = merged.get(key).unwrap();
            assert_eq!(value.source_span(), base.get(key).unwrap().source_span());
            assert_eq!(value.source().unwrap().as_ref(), "base");
            assert_eq!(
                value.contributing_locations().unwrap().as_slice(),
                &[location(next.get(key).unwrap())]
            );
        }
        let result = store
            .validate_value(
                &merged,
                SchemaName::AvdDesign,
                Some(&validation::Configuration {
                    return_coerced_data: true,
                    ..Default::default()
                }),
            )
            .unwrap();
        for path in ["items", "settings"] {
            let error = result
                .result
                .errors
                .iter()
                .find(|error| error.path.to_string() == path)
                .unwrap();
            assert_eq!(error.source.as_deref(), Some("base"));
            assert_eq!(error.span, base.get(path).unwrap().source_span());
            assert_eq!(
                error.contributing_locations,
                [location(next.get(path).unwrap())]
            );
        }
        // Uniqueness checking retains locations after temporary child views have
        // gone away, including contributions on the collection being compared.
        for index in 0..2 {
            let error = result
                .result
                .errors
                .iter()
                .find(|error| error.path.to_string() == format!("records[{index}].settings"))
                .unwrap();
            let records = next.get("records").unwrap().as_sequence().unwrap();
            let record = records[index].as_node();
            assert_eq!(error.source.as_deref(), Some("base"));
            assert_eq!(
                error.contributing_locations,
                [location(record.get("settings").unwrap())]
            );
        }
        let coerced = result.coerced.unwrap();
        for key in ["items", "settings"] {
            let before = merged.get(key).unwrap();
            let after = coerced.get(key).unwrap();
            assert!(Arc::ptr_eq(
                before.contributing_locations().unwrap(),
                after.contributing_locations().unwrap()
            ));
        }
        let items = coerced.get("items").unwrap();
        let scalar = items.as_sequence().unwrap().iter().nth(2).unwrap().value();
        assert_eq!(scalar.as_i64(), Some(3));
        assert_eq!(scalar.source().unwrap().as_ref(), "next");
        assert!(scalar.contributing_locations().is_none());
        let json = serde_json::to_value(&result.result.errors).unwrap();
        assert_eq!(json[0]["contributing_locations"][0]["source"], "next");
    }

    #[test]
    fn contribution_locations_accumulate_deduplicate_and_reset_on_replacement() {
        let base = yaml("items: [1]\n", "base");
        let next = yaml("items: [2]\n", "same-source");
        let last = yaml("# different declaration\nitems: [3]\n", "same-source");
        let incoming = merge_borrowed(&next, [&last], &NoSchema, MergeOptions::default()).unwrap();
        let merged = merge(
            MergedValue::new(&base),
            [incoming],
            &NoSchema,
            MergeOptions::default(),
        )
        .unwrap();
        let retained = merged.clone();
        let again = merge(
            merged,
            [MergedValue::new(&next)],
            &NoSchema,
            MergeOptions::default(),
        )
        .unwrap();
        for root in [&retained, &again] {
            let items = root.get("items").unwrap();
            let locations = items.contributing_locations().unwrap();
            assert_eq!(locations.len(), 2);
            assert_eq!(locations[0].source.as_deref(), Some("same-source"));
            assert_eq!(locations[1].source.as_deref(), Some("same-source"));
            assert_ne!(locations[0].span, locations[1].span);
            assert!(Arc::ptr_eq(
                locations[0].source.as_ref().unwrap(),
                next.source.as_ref().unwrap()
            ));
        }
        for strategy in [ListMerge::Keep, ListMerge::KeepMerge] {
            let kept = merge(
                again.clone(),
                [MergedValue::new(&last)],
                &NoSchema,
                MergeOptions {
                    list_merge: strategy,
                    ..MergeOptions::default()
                },
            )
            .unwrap();
            assert_eq!(
                kept.get("items").unwrap().contributing_locations(),
                again.get("items").unwrap().contributing_locations()
            );
        }
        for options in [
            MergeOptions {
                list_merge: ListMerge::Replace,
                ..MergeOptions::default()
            },
            MergeOptions {
                mode: MergeMode::Shallow,
                ..MergeOptions::default()
            },
        ] {
            let replaced =
                merge(again.clone(), [MergedValue::new(&last)], &NoSchema, options).unwrap();
            let items = replaced.get("items").unwrap();
            assert!(items.contributing_locations().is_none());
            assert_eq!(
                items.source_span(),
                last.get("items").unwrap().source_span()
            );
        }
        let scalar = yaml("items: replaced", "scalar");
        let replaced = merge(
            again,
            [MergedValue::new(&scalar)],
            &NoSchema,
            MergeOptions::default(),
        )
        .unwrap();
        assert!(
            replaced
                .get("items")
                .unwrap()
                .contributing_locations()
                .is_none()
        );
    }

    #[test]
    fn borrowed_collections_record_contributions_without_changing_contents() {
        for text in ["value: {nested: [1, 2]}", "- {nested: [1, 2]}"] {
            let base = yaml(text, "base");
            let next = yaml(text, "next");
            let last = yaml(text, "last");
            let fresh = yaml(text, "fresh");
            let incoming =
                merge_borrowed(&next, [&last], &NoSchema, MergeOptions::default()).unwrap();
            let mut target = MergedValue::new(&base);
            target.add_contributing_locations(&target.clone());
            assert!(target.as_original().is_some());
            let borrowed = target.clone();
            target.add_contributing_locations(&incoming);
            assert_eq!(target.identity(), base.identity());
            assert_eq!(target.source(), base.source());
            assert_eq!(target.source_span(), base.source_span());
            let locations = target.contributing_locations().unwrap();
            assert_eq!(locations.len(), 2);
            for (location, original) in locations.iter().zip([&next, &last]) {
                assert_eq!(location.source.as_ref(), original.source());
                assert_eq!(location.span, original.source_span());
            }
            assert!(borrowed.as_original().is_some());
            assert!(borrowed.contributing_locations().is_none());
            if let Some(child) = target.get("value") {
                assert!(std::ptr::eq(
                    child.as_original().unwrap(),
                    base.get("value").unwrap(),
                ));
            } else {
                let schema_merge::MergedSequence::Expanded(items) = target.as_sequence().unwrap()
                else {
                    panic!("expected expanded sequence");
                };
                let original = &base.as_sequence().unwrap()[0];
                assert!(std::ptr::eq(items[0].original().unwrap(), original));
                assert!(std::ptr::eq(
                    schema_merge::MergeableItem::value(&items[0])
                        .as_original()
                        .unwrap(),
                    original.as_node(),
                ));
            }
            let snapshot = target.clone();
            target.add_contributing_locations(&incoming);
            assert!(shares_container_storage(&snapshot, &target));
            assert!(Arc::ptr_eq(
                snapshot.contributing_locations().unwrap(),
                target.contributing_locations().unwrap(),
            ));
            target.add_contributing_locations(&MergedValue::new(&fresh));
            assert_eq!(target.contributing_locations().unwrap().len(), 3);
            assert_eq!(snapshot.contributing_locations().unwrap().len(), 2);
            assert_eq!(target.identity(), snapshot.identity());
        }
        let scalar = yaml("scalar", "base");
        let next = yaml("incoming", "next");
        let mut target = MergedValue::new(&scalar);
        target.add_contributing_locations(&MergedValue::new(&next));
        assert!(target.as_original().is_some());
        assert!(target.contributing_locations().is_none());
        let json = json!({"value": true});
        let mut unlocated = MergedValue::new(&json);
        unlocated.add_contributing_locations(&MergedValue::new(&json));
        assert!(unlocated.as_original().is_some());
        assert!(unlocated.contributing_locations().is_none());
    }

    #[test]
    fn equal_contributions_preserve_shared_history() {
        let base = yaml("items: [1]\n", "base");
        let next = yaml("items: [2]\n", "same-source");
        let last = yaml("# different declaration\nitems: [3]\n", "same-source");
        let again =
            merge_borrowed(&base, [&next, &last], &NoSchema, MergeOptions::default()).unwrap();
        // Equal source text and spans must deduplicate even with distinct Arc allocations.
        let same_location = yaml("items: [2]\n", "same-source");
        assert!(!Arc::ptr_eq(
            next.source.as_ref().unwrap(),
            same_location.source.as_ref().unwrap()
        ));
        let repeated = merge(
            again.clone(),
            [MergedValue::new(&same_location)],
            &NoSchema,
            MergeOptions::default(),
        )
        .unwrap();
        assert!(Arc::ptr_eq(
            again
                .get("items")
                .unwrap()
                .contributing_locations()
                .unwrap(),
            repeated
                .get("items")
                .unwrap()
                .contributing_locations()
                .unwrap(),
        ));
        let fresh = yaml("items: [4]\n", "fresh");
        let extended = merge(
            again.clone(),
            [MergedValue::new(&fresh)],
            &NoSchema,
            MergeOptions::default(),
        )
        .unwrap();
        assert_eq!(
            again
                .get("items")
                .unwrap()
                .contributing_locations()
                .unwrap()
                .len(),
            2
        );
        assert_eq!(
            extended
                .get("items")
                .unwrap()
                .contributing_locations()
                .unwrap()
                .len(),
            3
        );
        assert_eq!(
            extended
                .get("items")
                .unwrap()
                .contributing_locations()
                .unwrap()[2]
                .source
                .as_deref(),
            Some("fresh")
        );
    }

    #[test]
    fn scalar_errors_do_not_inherit_collection_contributions() {
        use validation::StoreValidate as _;
        let store = Store::from_json(
            &json!({"eos_config": {"type": "dict"}, "avd_design": {"type": "dict", "keys": {
                "items": {"type": "list", "items": {"type": "int"}}
            }}})
            .to_string(),
        )
        .unwrap();
        let base = yaml("items: [1]\n", "base");
        let next = yaml("items: [invalid]\n", "next");
        let merged = merge_borrowed(&base, [&next], &NoSchema, MergeOptions::default()).unwrap();
        let result = store
            .validate_value(&merged, SchemaName::AvdDesign, None)
            .unwrap();
        assert_eq!(result.result.errors.len(), 1);
        let error = &result.result.errors[0];
        assert_eq!(error.source.as_deref(), Some("next"));
        assert_eq!(error.path.to_string(), "items[1]");
        assert_eq!(error.contributing_locations, []);
        assert!(
            serde_json::to_value(error)
                .unwrap()
                .get("contributing_locations")
                .is_none()
        );
    }

    #[test]
    fn schema_navigation_borrows_original_and_generated_string_storage() {
        use schema_data::SchemaDataValue as _;
        let input = yaml("'leaf'", "base");
        let original = schema_merge::DataValue::Original(&input);
        assert_eq!(original.as_str(), Some("leaf"));
        assert!(matches!(
            original.as_scalar_string(),
            Some(std::borrow::Cow::Borrowed("leaf"))
        ));
        let value = MergedValue::new(&input).coerce_str("spine".into());
        assert_eq!(
            schema_merge::DataValue::Merged(&value).as_str(),
            Some("spine")
        );
        assert!(matches!(
            schema_merge::DataValue::Merged(&value).as_scalar_string(),
            Some(std::borrow::Cow::Borrowed("spine"))
        ));
        let integer = yaml("12", "base");
        assert!(
            schema_merge::DataValue::Original(&integer)
                .as_str()
                .is_none()
        );
    }

    #[test]
    fn schema_navigation_formats_original_and_generated_scalars() {
        use schema_data::SchemaDataValue as _;
        fn check<V: schema_merge::MergeBackend>(value: &V, expected: Option<&str>) {
            assert_eq!(
                schema_merge::DataValue::Original(value)
                    .as_scalar_string()
                    .as_deref(),
                expected
            );
            let merged = MergedValue::new(value);
            assert_eq!(
                schema_merge::DataValue::Merged(&merged)
                    .as_scalar_string()
                    .as_deref(),
                expected
            );
            let generated = merged.coerce_int(42);
            assert_eq!(
                schema_merge::DataValue::Merged(&generated)
                    .as_scalar_string()
                    .as_deref(),
                Some("42")
            );
        }
        for (text, expected) in [
            ("12", Some("12")),
            ("1.5", Some("1.5")),
            ("true", Some("True")),
            ("false", Some("False")),
            ("null", None),
            ("[]", None),
            ("{}", None),
        ] {
            check(&serde_json::from_str::<Value>(text).unwrap(), expected);
            check(&yaml(text, "base"), expected);
        }
        check(&yaml("0xC", "base"), Some("12"));
    }

    #[test]
    fn keyed_keep_without_matches_preserves_shared_storage() {
        let base = yaml("items: [{name: a, old: true}]\n", "base");
        let unmatched = yaml("items: [{name: b, new: true}]\n", "unmatched");
        let matched = yaml("items: [{name: a, new: true}]\n", "matched");
        let store = store();
        let schema = StoreSchema::new(&store, SchemaName::AvdDesign).unwrap();
        let options = MergeOptions {
            list_merge: ListMerge::KeepMerge,
            ..MergeOptions::default()
        };
        let merged = merge_borrowed(&base, [&matched], &schema, options).unwrap();
        let retained = merged.clone();
        let ignored_shared = merge(
            merged.clone(),
            [MergedValue::new(&unmatched)],
            &schema,
            options,
        )
        .unwrap();
        let before_items = retained.get("items").unwrap();
        let after_items = ignored_shared.get("items").unwrap();
        let schema_merge::MergedSequence::Expanded(before) = before_items.as_sequence().unwrap()
        else {
            panic!("expected expanded sequence");
        };
        let schema_merge::MergedSequence::Expanded(after) = after_items.as_sequence().unwrap()
        else {
            panic!("expected expanded sequence");
        };
        assert!(std::ptr::eq(before, after));
        assert!(Arc::ptr_eq(
            before_items.contributing_locations().unwrap(),
            after_items.contributing_locations().unwrap(),
        ));
        let changed = yaml("items: [{name: a, new: false}]", "changed");
        let changed_shared = merge(
            merged.clone(),
            [MergedValue::new(&changed)],
            &schema,
            options,
        )
        .unwrap();
        let changed_items = changed_shared.get("items").unwrap();
        let schema_merge::MergedSequence::Expanded(changed_sequence) =
            changed_items.as_sequence().unwrap()
        else {
            panic!("expected expanded sequence");
        };
        assert!(!std::ptr::eq(before, changed_sequence));
        assert_eq!(
            schema_merge::MergeableItem::value(&before[0])
                .get("new")
                .unwrap()
                .as_bool(),
            Some(true)
        );
        assert_eq!(
            schema_merge::MergeableItem::value(&changed_sequence[0])
                .get("new")
                .unwrap()
                .as_bool(),
            Some(false)
        );
    }

    #[test]
    fn ignored_list_inputs_add_no_contribution_but_keyed_matches_do() {
        let base = yaml("items: [{name: a, old: true}]\n", "base");
        let unmatched = yaml("items: [{name: b, new: true}]\n", "unmatched");
        let matched = yaml("items: [{name: a, new: true}]\n", "matched");
        let store = store();
        let schema = StoreSchema::new(&store, SchemaName::AvdDesign).unwrap();
        let options = MergeOptions {
            list_merge: ListMerge::KeepMerge,
            ..MergeOptions::default()
        };
        let ignored = merge_borrowed(&base, [&unmatched], &schema, options).unwrap();
        assert!(
            ignored
                .get("items")
                .unwrap()
                .contributing_locations()
                .is_none()
        );
        assert!(std::ptr::eq(
            ignored.get("items").unwrap().as_original().unwrap(),
            base.get("items").unwrap(),
        ));
        let empty = yaml("items: []", "empty");
        let ignored_empty = merge_borrowed(&base, [&empty], &schema, options).unwrap();
        assert!(ignored_empty.get("items").unwrap().as_original().is_some());

        let merged = merge_borrowed(&base, [&matched], &schema, options).unwrap();
        let items = merged.get("items").unwrap();
        assert_eq!(items.contributing_locations().unwrap().len(), 1);
        assert_eq!(
            items.contributing_locations().unwrap()[0].source.as_deref(),
            Some("matched")
        );
        let item = items.as_sequence().unwrap().iter().next().unwrap().value();
        assert_eq!(item.contributing_locations().unwrap().len(), 1);
        assert_eq!(
            item.contributing_locations().unwrap()[0].source.as_deref(),
            Some("matched")
        );

        let identical = yaml("items: [{name: a, old: true}]\n", "identical");
        let duplicate = merge_borrowed(
            &base,
            [&identical],
            &NoSchema,
            MergeOptions {
                list_merge: ListMerge::AppendUnique,
                ..MergeOptions::default()
            },
        )
        .unwrap();
        assert!(
            duplicate
                .get("items")
                .unwrap()
                .contributing_locations()
                .is_none()
        );
    }
}
