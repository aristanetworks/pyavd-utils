// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::borrow::Cow;
use std::sync::Arc;

use crate::Node;
use crate::ParseOptions;
use crate::ParsedYaml;
use crate::Value;
use crate::parse_with_options;
use crate::parse_with_source;

#[test]
fn retains_input_allocation_and_borrowed_text_after_move() {
    let input = String::from("hello # comment\n");
    let input_pointer = input.as_ptr();
    let original = ParsedYaml::parse(input);
    let mut values = Vec::new();
    values.push(original);
    let parsed = values.pop().unwrap();

    assert_eq!(parsed.input().as_ptr(), input_pointer);
    assert_eq!(parsed.errors(), []);
    let node = parsed.documents().first().unwrap();
    let Value::String(Cow::Borrowed(text)) = &node.value else {
        panic!("expected borrowed scalar");
    };
    assert_eq!(*text, "hello");
    assert_eq!(text.as_ptr(), parsed.input().as_ptr());
    assert_eq!(parsed.input().get(node.span.to_range()), Some("hello"));
    let comment = node.trailing_comment().unwrap();
    assert!(matches!(&comment.text, Cow::Borrowed(_)));
}

#[test]
fn keeps_decoded_strings_owned() {
    let parsed = ParsedYaml::parse(String::from("\"hello\\nworld\""));
    assert_eq!(parsed.errors(), []);
    assert!(matches!(
        &parsed.documents().first().unwrap().value,
        Value::String(Cow::Owned(text)) if text == "hello\nworld"
    ));
}

#[test]
fn shares_source_identifier_with_keys_and_nested_nodes() {
    fn assert_source(node: &Node<'_>, source: &Arc<str>) {
        assert!(Arc::ptr_eq(node.source.as_ref().unwrap(), source));
        match &node.value {
            Value::Mapping(pairs) => {
                for pair in pairs {
                    assert_source(&pair.key, source);
                    assert_source(&pair.value, source);
                }
            }
            Value::Sequence(items) => {
                for item in items {
                    assert_source(&item.node, source);
                }
            }
            _ => {}
        }
    }

    let source: Arc<str> = Arc::from("config.yaml");
    let parsed = ParsedYaml::parse_with_source(
        String::from("items:\n  - name: example\n"),
        Some(Arc::clone(&source)),
    );
    assert_eq!(parsed.errors(), []);
    assert_source(parsed.documents().first().unwrap(), &source);
}

#[test]
fn matches_owned_parser_documents_metadata_and_errors() {
    let source: Arc<str> = Arc::from("config.yaml");
    for input in [
        "",
        " \n\t\n",
        "# comment only\n",
        "hello",
        "name: café # comment\n---\nitems: [one, two]\n",
        "base: &base {name: example}\ncopy: *base\n",
        "tagged: !custom value\nblock: |\n  hello\n  world\n",
        "valid: yes\ninvalid: *missing\nkept: value\n",
    ] {
        let parsed = ParsedYaml::parse_with_source(input.to_owned(), Some(Arc::clone(&source)));
        let (documents, errors) = parse_with_source(input, Some(Arc::clone(&source)));
        assert_eq!(parsed.input(), input);
        assert_eq!(parsed.documents(), documents, "input: {input:?}");
        assert_eq!(parsed.errors(), errors, "input: {input:?}");
    }
}

#[test]
fn compaction_reclaims_capacity_without_changing_documents() {
    fn capacities(root: &Node<'_>) -> (usize, usize, usize) {
        let Value::Mapping(pairs) = &root.value else {
            panic!("expected root mapping");
        };
        let Value::Sequence(items) = &pairs.first().unwrap().value.value else {
            panic!("expected sequence in first mapping entry");
        };
        let Value::Mapping(nested) = &pairs.last().unwrap().value.value else {
            panic!("expected mapping in last mapping entry");
        };
        (pairs.capacity(), items.capacity(), nested.capacity())
    }

    let input = "small: [one, two]\nlarge: {a: 1, b: 2, c: 3, d: 4, e: 5}";
    let options = ParseOptions {
        compact_collections: true,
    };
    let source: Arc<str> = Arc::from("config.yaml");
    let default = ParsedYaml::parse_with_source(input.to_owned(), Some(Arc::clone(&source)));
    let compacted =
        ParsedYaml::parse_with_options(input.to_owned(), Some(Arc::clone(&source)), options);
    let (owned, errors) = parse_with_options(input, Some(source), options);

    assert_eq!(compacted.errors(), []);
    assert_eq!(errors, []);
    assert_eq!(default.documents(), compacted.documents());
    assert_eq!(compacted.documents(), owned);

    let (mapping, sequence, dense) = capacities(default.documents().first().unwrap());
    for documents in [compacted.documents(), owned.as_slice()] {
        let (compact_mapping, compact_sequence, _) = capacities(documents.first().unwrap());
        assert!(compact_mapping < mapping);
        assert!(compact_sequence < sequence);
    }
    assert_eq!(capacities(compacted.documents().first().unwrap()).2, dense);
}

#[test]
fn retains_partial_documents_and_error_spans() {
    let parsed = ParsedYaml::parse(String::from("valid: yes\ninvalid: *missing\nkept: value\n"));
    assert_ne!(parsed.documents(), []);
    assert_ne!(parsed.errors(), []);
    for error in parsed.errors() {
        assert!(parsed.input().get(error.span.to_range()).is_some());
    }
    assert!(parsed.documents().first().unwrap().source.is_none());
}
