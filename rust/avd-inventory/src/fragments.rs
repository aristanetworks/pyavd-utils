// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::sync::Arc;

use avdschema::DictView;
use avdschema::RootKeyResolver;
use avdschema::SchemaView;
use schema_merge::MergeBackend;
use schema_merge::MergeOptions;
use schema_merge::MergedValue;
use serde_json::Value;
use yaml_parser::Node;
use yaml_parser::ParseOptions;
use yaml_parser::ParsedYaml;

use crate::AddFragmentError;
use crate::FragmentErrorKind;
use crate::ValidationError;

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

/// Stored input to inventory collection.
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

/// Schema requested when materializing a deferred fragment.
#[derive(Clone, Copy, Debug)]
pub enum FragmentSchema<'scope, 'store, 'names> {
    /// Only selector fields; unrelated Python values must not be accessed.
    Selectors(DictView<'store>),
    /// Full AVD Design inputs under the effective selectors.
    Resolved(&'scope RootKeyResolver<'store, 'names>),
    /// A schema without AVD Design selectors.
    Static(SchemaView<'store>),
}
impl FragmentSchema<'_, '_, '_> {
    /// Whether a root key's value is relevant to this schema.
    pub fn includes(self, key: &str) -> bool {
        match self {
            Self::Selectors(schema) | Self::Static(SchemaView::Dict(schema)) => {
                schema.key(key).is_some()
            }
            Self::Resolved(resolver) => resolver.get(key).is_some(),
            Self::Static(_) => false,
        }
    }
}

/// An input format and its corresponding merge backend.
///
/// An `Inventory<F>` accepts only `F`, keeping every fragment in the same backend.
pub trait InventoryFragment: Sized {
    /// Stored fragment data, including any buffers borrowed by its root.
    type Storage: std::fmt::Debug + Send + Sync;
    /// Parsed root representation used by the merger and validator.
    type Value<'input>: MergeBackend<Key: Sync, Element: Sync> + Send + Sync + 'input;

    /// Borrow an eager decoded root with `Some`, or return `None` for deferred input.
    /// Deferred adapters must validate the mapping shape during `decode` without
    /// traversing its values, then implement schema-directed `load`.
    fn root(storage: &Self::Storage) -> Option<&Self::Value<'_>>;

    /// Materialize only the requested schema projection. Returned storage must remain
    /// valid for the inventory lifetime. Eager formats simply borrow their decoded root.
    fn load<'input>(
        storage: &'input Self::Storage,
        _schema: FragmentSchema<'_, '_, '_>,
    ) -> Result<&'input Self::Value<'input>, ValidationError> {
        Self::root(storage).ok_or_else(|| {
            ValidationError::Load("Fragment does not implement deferred loading".into())
        })
    }

    /// Prepare this fragment for collection. Eager formats decode their input;
    /// deferred formats retain the original source until `load` requests a schema.
    /// Inventory insertion calls this automatically.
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
    fn root(storage: &Self::Storage) -> Option<&Self::Value<'_>> {
        Some(&storage.0.documents()[0])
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

    fn root(storage: &Self::Storage) -> Option<&Self::Value<'_>> {
        Some(storage)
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

/// An already owned Python-shaped fragment. Conversion from interpreter objects
/// belongs to bindings; this adapter has no Python dependency.
#[derive(Debug)]
pub struct PyValueFragment {
    /// Owned fragment mapping.
    pub value: pyvalue::PyValue,
    /// Opaque fragment identifier.
    pub source: Arc<str>,
    /// Devices receiving this fragment.
    pub devices: Vec<String>,
    /// Merge policy for this fragment.
    pub merge: MergeOptions,
}
impl InventoryFragment for PyValueFragment {
    type Storage = pyvalue::PyValue;
    type Value<'input> = pyvalue::PyValue;
    fn root(storage: &Self::Storage) -> Option<&Self::Value<'_>> {
        Some(storage)
    }
    fn decode(self) -> Result<ParsedFragment<Self::Storage>, AddFragmentError> {
        Ok(ParsedFragment {
            value: self.value,
            source: self.source,
            devices: self.devices,
            merge: self.merge,
        })
    }
    fn encode_json(value: &MergedValue<'_, Self::Value<'_>>) -> Result<String, serde_json::Error> {
        crate::json::encode(value)
    }
}
