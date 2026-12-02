// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::borrow::Cow;

use schema_data::SchemaDataMapping;
use schema_data::SchemaDataSequence;
use schema_data::SchemaDataValue;

use crate::MappingPair;
use crate::SequenceItem;
use crate::Value;

#[derive(Debug, Clone, Copy)]
/// Schema-data mapping view over a YAML mapping's raw pair slice.
pub struct YamlMapping<'a, 'input>(&'a [MappingPair<'input>]);

#[derive(Debug, Clone, Copy)]
pub struct YamlSequence<'a, 'input>(&'a [SequenceItem<'input>]);

impl<'a, 'input> YamlMapping<'a, 'input> {
    /// Create a schema-data mapping view from a YAML mapping pair slice.
    pub fn new(pairs: &'a [MappingPair<'input>]) -> Self {
        Self(pairs)
    }
}

impl<'a, 'input: 'a> SchemaDataValue<'a> for &'a Value<'input> {
    type Mapping = YamlMapping<'a, 'input>;
    type Sequence = YamlSequence<'a, 'input>;

    fn as_mapping(self) -> Option<Self::Mapping> {
        match self {
            Value::Mapping(pairs) => Some(YamlMapping(pairs.as_slice())),
            _ => None,
        }
    }

    fn as_sequence(self) -> Option<Self::Sequence> {
        match self {
            Value::Sequence(items) => Some(YamlSequence(items.as_slice())),
            _ => None,
        }
    }

    fn as_str(self) -> Option<&'a str> {
        match self {
            Value::String(text) => Some(text.as_ref()),
            _ => None,
        }
    }

    fn as_scalar_string(self) -> Option<Cow<'a, str>> {
        match self {
            Value::String(value) => Some(Cow::Borrowed(value.as_ref())),
            Value::Int(value) => Some(Cow::Owned(value.to_string())),
            Value::Float(value) => Some(Cow::Owned(value.to_string())),
            Value::Bool(value) => Some(Cow::Borrowed(if *value { "True" } else { "False" })),
            _ => None,
        }
    }
}

impl<'a, 'input: 'a> SchemaDataMapping<'a> for YamlMapping<'a, 'input> {
    type Value = &'a Value<'input>;
    type Keys = YamlMappingKeys<'a, 'input>;

    fn get(&self, key: &str) -> Option<Self::Value> {
        self.0.iter().find_map(|pair| match &pair.key.value {
            Value::String(text) if text.as_ref() == key => Some(&pair.value.value),
            _ => None,
        })
    }

    fn keys(&self) -> Self::Keys {
        YamlMappingKeys {
            inner: self.0.iter(),
        }
    }
}

#[derive(Debug)]
pub struct YamlMappingKeys<'a, 'input> {
    inner: std::slice::Iter<'a, MappingPair<'input>>,
}

impl<'a, 'input: 'a> Iterator for YamlMappingKeys<'a, 'input> {
    type Item = Cow<'a, str>;

    fn next(&mut self) -> Option<Self::Item> {
        self.inner.find_map(|pair| match &pair.key.value {
            Value::String(text) => Some(Cow::Borrowed(text.as_ref())),
            _ => None,
        })
    }
}

#[derive(Debug)]
pub struct SequenceValueIter<'a, 'input> {
    inner: std::slice::Iter<'a, SequenceItem<'input>>,
}

impl<'a, 'input> Iterator for SequenceValueIter<'a, 'input> {
    type Item = &'a Value<'input>;

    fn next(&mut self) -> Option<Self::Item> {
        self.inner.next().map(|item| &item.node.value)
    }
}

impl<'a, 'input: 'a> SchemaDataSequence<'a> for YamlSequence<'a, 'input> {
    type Value = &'a Value<'input>;
    type Iter = SequenceValueIter<'a, 'input>;

    fn iter(&self) -> Self::Iter {
        SequenceValueIter {
            inner: self.0.iter(),
        }
    }
}

#[cfg(test)]
mod tests {
    use std::borrow::Cow;

    use avdschema::SchemaView;
    use avdschema::Store;
    use avdschema::StoreSource;
    use avdschema::resolve_root_keys;
    use schema_data::SchemaDataMapping as _;
    use schema_data::SchemaDataSequence as _;
    use schema_data::SchemaDataValue as _;

    use super::YamlMapping;
    use super::YamlSequence;
    use crate::Integer;
    use crate::MappingPair;
    use crate::Node;
    use crate::SequenceItem;
    use crate::Span;
    use crate::Value;
    use crate::parse;
    use crate::serde::from_str;

    fn string_value(value: &'static str) -> Value<'static> {
        Value::String(Cow::Borrowed(value))
    }

    fn string_node(value: &'static str) -> Node<'static> {
        Node::new(string_value(value), Span::default(), None)
    }

    fn int_node(value: i64) -> Node<'static> {
        Node::new(Value::Int(Integer::I64(value)), Span::default(), None)
    }

    fn mapping_pair(key: Node<'static>, value: Node<'static>) -> MappingPair<'static> {
        MappingPair::new(Span::default(), key, value)
    }

    fn sequence_item(value: Value<'static>) -> SequenceItem<'static> {
        SequenceItem::new(Span::default(), Node::new(value, Span::default(), None))
    }

    fn parse_single_document(input: &str) -> Node<'static> {
        let (docs, errors) = parse(input);
        assert!(errors.is_empty(), "unexpected parse errors: {errors:?}");
        assert_eq!(docs.len(), 1);
        docs.into_iter().next().unwrap()
    }

    fn test_store() -> Store {
        let source: StoreSource = from_str(
            "
eos_config:
  type: dict
avd_design:
  type: dict
  keys:
    key2:
      type: str
      description: this is from key2
    node_type_keys:
      type: list
      items:
        type: dict
        keys:
          key:
            type: str
  dynamic_keys:
    node_type_keys.key:
      type: int
      max: 10
",
        )
        .unwrap();
        Store::compile(&source).unwrap()
    }

    #[test]
    fn schema_data_value_views_match_value_variants() {
        let mapping = Value::Mapping(vec![mapping_pair(
            string_node("key"),
            Node::new(Value::Bool(true), Span::default(), None),
        )]);
        let sequence = Value::Sequence(vec![sequence_item(Value::Bool(true))]);
        let string = string_value("value");
        let int = Value::Int(Integer::I64(7));

        assert!((&mapping).as_mapping().is_some());
        assert!((&mapping).as_sequence().is_none());
        assert!((&mapping).as_str().is_none());

        assert!((&sequence).as_mapping().is_none());
        assert!((&sequence).as_sequence().is_some());
        assert!((&sequence).as_str().is_none());

        assert_eq!((&string).as_str(), Some("value"));
        assert!((&string).as_mapping().is_none());
        assert!((&string).as_sequence().is_none());

        assert!((&int).as_mapping().is_none());
        assert!((&int).as_sequence().is_none());
        assert!((&int).as_str().is_none());
    }

    #[test]
    fn mapping_lookup_returns_first_matching_string_key() {
        let mapping = vec![
            mapping_pair(
                string_node("dup"),
                Node::new(Value::Int(Integer::I64(1)), Span::default(), None),
            ),
            mapping_pair(
                string_node("dup"),
                Node::new(Value::Int(Integer::I64(2)), Span::default(), None),
            ),
        ];
        let slice = YamlMapping(mapping.as_slice());

        let found = slice.get("dup");

        assert!(matches!(found, Some(Value::Int(Integer::I64(1)))));
        assert!(std::ptr::eq(
            std::ptr::from_ref(found.unwrap()),
            std::ptr::from_ref(&mapping.first().unwrap().value.value),
        ));
    }

    #[test]
    fn mapping_lookup_returns_none_for_missing_key() {
        let mapping = vec![mapping_pair(
            string_node("present"),
            Node::new(Value::Bool(true), Span::default(), None),
        )];

        assert_eq!(YamlMapping(mapping.as_slice()).get("missing"), None);
    }

    #[test]
    fn mapping_lookup_ignores_non_string_keys() {
        let mapping = vec![mapping_pair(
            int_node(1),
            Node::new(string_value("value"), Span::default(), None),
        )];

        assert_eq!(YamlMapping(mapping.as_slice()).get("1"), None);
    }

    #[test]
    fn sequence_iteration_yields_values_in_order() {
        let sequence = vec![
            sequence_item(Value::Bool(true)),
            sequence_item(string_value("two")),
            sequence_item(Value::Int(Integer::I64(3))),
        ];
        let sequence_view = YamlSequence(sequence.as_slice());

        let values = sequence_view.iter().collect::<Vec<_>>();

        assert!(matches!(values.first(), Some(Value::Bool(true))));
        assert!(matches!(
            values.get(1),
            Some(Value::String(text)) if text.as_ref() == "two"
        ));
        assert!(matches!(values.get(2), Some(Value::Int(Integer::I64(3)))));
    }

    #[test]
    fn walk_follows_nested_dict_path_on_parsed_yaml() {
        let doc = parse_single_document(
            "
outer:
  inner:
    leaf: value
",
        );
        let mut trail = Vec::new();

        let walked = (&doc.value).walk(["outer", "inner", "leaf"].into_iter(), Some(&mut trail));

        let key = vec!["outer".into(), "inner".into(), "leaf".into()];
        assert_eq!(walked.len(), 1);
        assert!(matches!(
            walked.get(&key).copied(),
            Some(Value::String(text)) if text.as_ref() == "value"
        ));
    }

    #[test]
    fn walk_collects_multiple_trails_across_list_of_dicts() {
        let doc = parse_single_document(
            "
items:
  - inner: one
  - inner: two
  - other: skip
",
        );
        let mut trail = Vec::new();

        let walked = (&doc.value).walk(["items", "inner"].into_iter(), Some(&mut trail));

        assert_eq!(walked.len(), 2);
        assert!(matches!(
            walked
                .get(&vec!["items".into(), "inner".into(), "0".into()])
                .copied(),
            Some(Value::String(text)) if text.as_ref() == "one"
        ));
        assert!(matches!(
            walked
                .get(&vec!["items".into(), "inner".into(), "1".into()])
                .copied(),
            Some(Value::String(text)) if text.as_ref() == "two"
        ));
    }

    #[test]
    fn get_dynamic_keys_handles_string_sequence_wrong_type_and_missing_root() {
        let store = Store::from_json(
            r#"{"eos_config":{"type":"dict"},"avd_design":{"type":"dict","dynamic_keys":{"node_type_keys.key":{"type":"int"},"network_services_keys.name":{"type":"bool"},"custom_node_type_keys.key":{"type":"str"}}}}"#,
        )
        .unwrap();
        let Some(SchemaView::AvdDesignRoot(schema)) = store.get(avdschema::SchemaName::AvdDesign)
        else {
            panic!("test schema should be a dictionary")
        };

        let string_doc =
            parse_single_document("node_type_keys: [{key: single}, {key: absent}]\nsingle: 1\n");
        let string_dynamic_keys =
            resolve_root_keys(schema, (&string_doc.value).as_mapping().unwrap(), None);
        assert_eq!(
            string_dynamic_keys.keys().cloned().collect::<Vec<_>>(),
            vec!["single".to_owned()]
        );

        let sequence_doc = parse_single_document(
            "network_services_keys: [{name: one}, {name: two}, {name: 7}, {name: true}, {name: 1.5}, {name: 1.0}, {name: 1e0}, {name: null}, {name: {}}]\none: true\ntwo: null\n7: true\ntrue: true\n1.5: true\n1.0: true\n1e0: true\n",
        );
        let sequence_dynamic_keys =
            resolve_root_keys(schema, (&sequence_doc.value).as_mapping().unwrap(), None);
        assert_eq!(
            sequence_dynamic_keys
                .keys()
                .map(String::as_str)
                .collect::<std::collections::BTreeSet<_>>(),
            std::collections::BTreeSet::from(["one", "two"])
        );

        for value in ["7", "true", "1.5", "1.0", "1e0", "null", "{}"] {
            let wrong_type_doc = parse_single_document(&format!(
                "custom_node_type_keys: [{{key: {value}}}]\n\"{value}\": true\n"
            ));
            let wrong_type_dynamic_keys =
                resolve_root_keys(schema, (&wrong_type_doc.value).as_mapping().unwrap(), None);
            assert!(wrong_type_dynamic_keys.is_empty(), "accepted {value}");
        }

        let missing_root_doc = parse_single_document("other: value\n");
        let missing_root_dynamic_keys = resolve_root_keys(
            schema,
            (&missing_root_doc.value).as_mapping().unwrap(),
            None,
        );
        assert!(missing_root_dynamic_keys.is_empty());
    }

    #[test]
    fn schema_keys_include_dynamic_keys_for_parsed_yaml() {
        let store = test_store();
        let Some(SchemaView::AvdDesignRoot(schema)) = store.get(avdschema::SchemaName::AvdDesign)
        else {
            panic!("eos_config should be a dictionary")
        };
        let doc = parse_single_document(
            "
node_type_keys:
  - key: one
  - key: two
key2: value
one: 1
two: 2
",
        );

        let dynamic_keys = resolve_root_keys(schema, (&doc.value).as_mapping().unwrap(), None);

        assert_eq!(schema.dict().keys().count() + dynamic_keys.len(), 4);
        assert!(schema.dict().key("key2").is_some());
        assert!(schema.dict().key("node_type_keys").is_some());
        assert!(dynamic_keys.contains_key("one"));
        assert!(dynamic_keys.contains_key("two"));
    }

    #[test]
    fn get_schema_from_path_works_with_parsed_yaml_values() {
        let store = test_store();
        let doc = parse_single_document(
            "
node_type_keys:
  - key: one
  - key: two
key2: value
",
        );

        let root = store
            .get_schema_from_path(avdschema::SchemaName::AvdDesign, &[], &doc.value, None)
            .unwrap();
        assert!(matches!(root, Some(SchemaView::AvdDesignRoot(_))));

        let static_key = store
            .get_schema_from_path(
                avdschema::SchemaName::AvdDesign,
                &["key2".to_owned()],
                &doc.value,
                None,
            )
            .unwrap();
        let Some(SchemaView::Str(static_key)) = static_key else {
            panic!("key2 should be a string")
        };
        assert_eq!(static_key.common().description(), Some("this is from key2"));

        let dynamic_key = store
            .get_schema_from_path(
                avdschema::SchemaName::AvdDesign,
                &["two".to_owned()],
                &doc.value,
                None,
            )
            .unwrap();
        let Some(SchemaView::Int(dynamic_key)) = dynamic_key else {
            panic!("two should be a dynamic integer key")
        };
        assert_eq!(dynamic_key.max(), Some(10));
    }
}
