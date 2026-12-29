// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::sync::Arc;

use schema_merge::MergeBackend;
use schema_merge::MergeOptions;
use schema_merge::MergedValue;
use serde_json::Value;
use yaml_parser::Node;
use yaml_parser::ParseOptions;
use yaml_parser::ParsedYaml;

use crate::AddFragmentError;
use crate::FragmentErrorKind;

/// YAML-encoded variables and the devices to which they apply.
#[derive(Debug)]
pub struct YamlFragment {
    /// A single YAML mapping document.
    pub yaml: String,
    /// Opaque source identifier used in diagnostics; it need not be unique.
    pub source: Arc<str>,
    /// Devices receiving this fragment, after their earlier fragments.
    pub devices: Vec<String>,
    /// Behavior when applying this fragment after each device's earlier fragments.
    pub merge: MergeOptions,
}

/// The original YAML text and its single parsed document.
#[derive(Debug)]
pub struct ParsedYamlFragment(ParsedYaml);

/// JSON-encoded variables and the devices to which they apply.
#[derive(Debug)]
pub struct JsonFragment {
    /// A JSON object.
    pub json: String,
    /// Opaque fragment source identifier. JSON values do not carry source spans.
    pub source: Arc<str>,
    /// Devices receiving this fragment, after their earlier fragments.
    pub devices: Vec<String>,
    /// Behavior when applying this fragment after each device's earlier fragments.
    pub merge: MergeOptions,
}

/// Decoded input to inventory collection.
///
/// The inventory retains the value and source, and records device membership in
/// its merge graph. Callers normally use `Inventory::add_fragment` directly.
#[derive(Debug)]
pub struct ParsedFragment<V> {
    /// Stored input for the decoded root. Inventory insertion requires a mapping root.
    pub value: V,
    /// Opaque source identifier for this fragment.
    pub source: Arc<str>,
    /// Devices receiving this fragment.
    pub devices: Vec<String>,
    /// Merge behavior of this incoming fragment.
    pub merge: MergeOptions,
}

/// An input format and its corresponding merge backend.
///
/// An `Inventory<F>` accepts only `F`, keeping every fragment in the same backend.
pub trait InventoryFragment: Sized {
    /// Stored fragment data, including any buffers borrowed by its root.
    type Storage: std::fmt::Debug + Send + Sync;
    /// Parsed root representation used by the merger and validator.
    type Value<'input>: MergeBackend<Key: Sync, Element: Sync> + Send + Sync + 'input;

    /// Borrow the decoded root from its storage.
    fn root(storage: &Self::Storage) -> &Self::Value<'_>;

    /// Decode this fragment. Inventory insertion calls this automatically.
    fn decode(self) -> Result<ParsedFragment<Self::Storage>, AddFragmentError>;

    /// Encode validated/coerced data without materializing another value tree.
    fn encode_json(value: &MergedValue<'_, Self::Value<'_>>) -> Result<String, serde_json::Error>;
}

impl InventoryFragment for YamlFragment {
    type Storage = ParsedYamlFragment;
    type Value<'input> = Node<'input>;

    #[allow(
        clippy::indexing_slicing,
        reason = "ParsedYamlFragment contains exactly one document"
    )]
    fn root(storage: &Self::Storage) -> &Self::Value<'_> {
        &storage.0.documents()[0]
    }

    fn decode(self) -> Result<ParsedFragment<Self::Storage>, AddFragmentError> {
        let value = ParsedYaml::parse_with_options(
            self.yaml,
            Some(self.source.clone()),
            ParseOptions {
                compact_collections: true,
            },
        );
        if !value.errors().is_empty() {
            return Err(AddFragmentError {
                source: self.source,
                devices: self.devices,
                kind: FragmentErrorKind::Yaml(value.errors().to_vec()),
            });
        }
        if value.documents().len() != 1 {
            return Err(AddFragmentError {
                source: self.source,
                devices: self.devices,
                kind: FragmentErrorKind::DocumentCount(value.documents().len()),
            });
        }
        Ok(ParsedFragment {
            value: ParsedYamlFragment(value),
            source: self.source,
            devices: self.devices,
            merge: self.merge,
        })
    }

    fn encode_json(value: &MergedValue<'_, Self::Value<'_>>) -> Result<String, serde_json::Error> {
        crate::json::encode(value)
    }
}

impl InventoryFragment for JsonFragment {
    type Storage = Value;
    type Value<'input> = Value;

    fn root(storage: &Self::Storage) -> &Self::Value<'_> {
        storage
    }

    fn decode(self) -> Result<ParsedFragment<Self::Storage>, AddFragmentError> {
        let value = match serde_json::from_str(&self.json) {
            Ok(value) => value,
            Err(error) => {
                return Err(AddFragmentError {
                    source: self.source,
                    devices: self.devices,
                    kind: FragmentErrorKind::Json(error),
                });
            }
        };
        Ok(ParsedFragment {
            value,
            source: self.source,
            devices: self.devices,
            merge: self.merge,
        })
    }

    fn encode_json(value: &MergedValue<'_, Self::Value<'_>>) -> Result<String, serde_json::Error> {
        crate::json::encode(value)
    }
}
