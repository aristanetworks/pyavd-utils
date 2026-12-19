// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Data-path traversal and dynamic-key resolution over compiled schema views.
//!
//! Static keys and list items can be followed without input data. Dynamic dictionary keys are
//! different: their concrete names come from values elsewhere in the input document, schema
//! defaults, and optional caller overrides, so they are resolved for each operation rather than
//! archived in [`Store`].

use std::borrow::Cow;
use std::collections::HashMap;
use std::hash::Hash;
use std::hash::Hasher;
use std::ptr;

use schema_data::SchemaDataMapping;
use schema_data::SchemaDataSequence as _;
use schema_data::SchemaDataValue;

use crate::ArchivedSchemaId;
use crate::AvdDesignRootView;
use crate::DeprecationView;
use crate::DictView;
use crate::DynamicKeyOverrides;
use crate::DynamicKeySource;
use crate::SchemaListValueView;
use crate::SchemaValueView;
use crate::SchemaView;
use crate::Store;
use crate::store::CUSTOM_STRUCTURED_CONFIGURATION_PREFIX;
use crate::views::schema_view;

/// Owned non-static root-key schema selections for one document.
///
/// Each input key maps to the schema used to validate it. Use this map with the same store
/// and root that produced it. Static keys and absent input keys are excluded.
pub type ResolvedRootKeys = HashMap<String, ArchivedSchemaId>;

/// Minimal metadata for a resolved schema node.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SchemaInfo<'a> {
    /// Schema type: `bool`, `int`, `str`, `list`, or `dict`.
    pub schema_type: &'static str,
    /// Primary key for a list schema, if configured; `None` for other types.
    pub primary_key: Option<&'a str>,
}

impl Store {
    /// Return minimal schema metadata at a data path.
    ///
    /// With `resolved_root_keys`, only the recorded dynamic and custom keys can resolve. Static keys
    /// always take precedence. Without it, lookup uses schema defaults. An empty map resolves
    /// no dynamic or custom keys.
    /// Numeric path components traverse list items.
    pub fn get_schema_info(
        &self,
        schema_name: crate::SchemaName,
        data_path: &[String],
        resolved_root_keys: Option<&ResolvedRootKeys>,
    ) -> Result<Option<SchemaInfo<'_>>, SchemaPathError> {
        let view = if let Some(keys) = resolved_root_keys {
            self.get_schema_from_path_with_resolved_keys(schema_name, data_path, keys)?
        } else {
            let empty_data = serde_json::json!({});
            self.get_schema_from_path(schema_name, data_path, &empty_data, None)?
        };
        let Some(view) = view else { return Ok(None) };
        let (schema_type, primary_key) = match view {
            SchemaView::Bool(_) => ("bool", None),
            SchemaView::Int(_) => ("int", None),
            SchemaView::Str(_) => ("str", None),
            SchemaView::List(schema) => ("list", schema.primary_key()),
            SchemaView::Dict(_) | SchemaView::AvdDesignRoot(_) => ("dict", None),
        };
        Ok(Some(SchemaInfo {
            schema_type,
            primary_key,
        }))
    }

    /// Resolve a data path using already identified root dynamic keys, without input data.
    ///
    /// The supplied map is authoritative: no dynamic defaults are resolved. Static root keys
    /// still take precedence.
    /// The records must come from validation against the same schema store and root.
    pub fn get_schema_from_path_with_resolved_keys(
        &self,
        schema_name: crate::SchemaName,
        data_path: &[String],
        resolved_root_keys: &ResolvedRootKeys,
    ) -> Result<Option<SchemaView<'_>>, SchemaPathError> {
        let root = self
            .get(schema_name)
            .ok_or(SchemaPathError::InvalidSchemaName(schema_name))?;
        let Some((root_key, path)) = data_path.split_first() else {
            return Ok(Some(root));
        };
        let (dict, supports_root_keys) = match root {
            SchemaView::Dict(dict) => (dict, false),
            SchemaView::AvdDesignRoot(root) => (root.dict(), true),
            _ => return Err(SchemaPathError::SchemaNotDict),
        };
        let schema = dict.key(root_key).or_else(|| {
            if !supports_root_keys {
                return None;
            }
            Some(schema_view(self, *resolved_root_keys.get(root_key)?))
        });
        schema.map_or(Ok(None), |schema| follow_path(schema, path))
    }

    /// Return the effective schema covering a data path.
    ///
    /// Dynamic keys are resolved at the AVD Design root from the supplied data and
    /// optional overrides. Static keys use direct lookup; numeric path components select list items.
    ///
    /// An empty path selects the root, and absent child schemas return `None`. Unknown
    /// roots, non-dictionary input for a dictionary root, and traversal through scalars
    /// return a path error.
    pub fn get_schema_from_path<'store, 'input, V>(
        &'store self,
        schema_name: crate::SchemaName,
        data_path: &[String],
        data_value: V,
        dynamic_key_overrides: Option<&DynamicKeyOverrides>,
    ) -> Result<Option<SchemaView<'store>>, SchemaPathError>
    where
        V: SchemaDataValue<'input>,
    {
        let Some(mut view) = self.get(schema_name) else {
            return Err(SchemaPathError::InvalidSchemaName(schema_name));
        };
        let mut path = data_path.iter();
        let Some(root_key) = path.next() else {
            return Ok(Some(view));
        };
        let input = data_value
            .as_mapping()
            .ok_or(SchemaPathError::ValueNotADict)?;
        let root_child = match view {
            SchemaView::Dict(schema) => schema.key(root_key),
            SchemaView::AvdDesignRoot(schema) => schema.dict().key(root_key).or_else(|| {
                let mut selected = None;
                visit_root_key_schemas(schema, input, dynamic_key_overrides, |key, id| {
                    if key == root_key {
                        selected = Some(id);
                    }
                });
                selected.map(|id| schema_view(self, id)).or_else(|| {
                    match schema.resolve_custom_key(
                        custom_structured_configuration_prefixes(schema.dict(), input),
                        root_key,
                    ) {
                        Some(KeyResolution::CustomSchema { schema, .. }) => Some(schema),
                        _ => None,
                    }
                })
            }),
            _ => return Err(SchemaPathError::SchemaNotDict),
        };
        let Some(root_child) = root_child else {
            return Ok(None);
        };
        view = root_child;

        follow_path(view, path.as_slice())
    }
}

impl<'store> DictView<'store> {
    /// Find a schema below this dictionary using keys and numeric list positions.
    pub fn schema_at_path(
        self,
        path: &[String],
    ) -> Result<Option<SchemaView<'store>>, SchemaPathError> {
        follow_path(SchemaView::Dict(self), path)
    }
}

/// Follow static dictionary keys and numeric list positions below a resolved root key.
fn follow_path<'a>(
    mut view: SchemaView<'a>,
    path: &[String],
) -> Result<Option<SchemaView<'a>>, SchemaPathError> {
    for component in path {
        view = match view {
            SchemaView::Dict(schema) => {
                let Some(child) = schema.key(component) else {
                    return Ok(None);
                };
                child
            }
            SchemaView::List(schema) if component.parse::<usize>().is_ok() => {
                let Some(items) = schema.items() else {
                    return Ok(None);
                };
                items
            }
            SchemaView::List(_) => return Ok(None),
            SchemaView::Bool(_)
            | SchemaView::Int(_)
            | SchemaView::Str(_)
            | SchemaView::AvdDesignRoot(_) => {
                return Err(SchemaPathError::InvalidTraversal);
            }
        };
    }
    Ok(Some(view))
}

/// Error encountered while mapping a data path to an effective schema.
#[derive(Clone, Debug, derive_more::Display)]
pub enum SchemaPathError {
    /// The requested schema root is not present.
    #[display("Schema name '{_0}' not found in the schema store")]
    InvalidSchemaName(crate::SchemaName),
    /// The operation requires a dictionary root schema.
    #[display("Root schema is not a dictionary")]
    SchemaNotDict,
    /// The supplied root data is not a dictionary.
    #[display("Root data is not a dictionary")]
    ValueNotADict,
    /// A path attempts to traverse through a scalar schema.
    #[display("Data path cannot be traversed through this schema node")]
    InvalidTraversal,
}

/// Resolve dynamic names and custom structured configuration matches at the AVD Design root.
///
/// Input values take precedence over schema defaults. Defaults are used only when the
/// source root is absent; present sources with no usable values suppress them. Caller
/// overrides are applied last. Removed dynamic-key schemas are excluded.
pub fn resolve_root_keys<'input, M: SchemaDataMapping<'input>>(
    schema: AvdDesignRootView<'_>,
    input: M,
    overrides: Option<&DynamicKeyOverrides>,
) -> ResolvedRootKeys {
    let resolver = schema.root_key_resolver(input, overrides);
    let dict = schema.dict();
    let mut selected = ResolvedRootKeys::new();
    for key in input.keys() {
        if dict.key(key.as_ref()).is_none() {
            resolver.select_non_static(key.as_ref(), &mut selected);
        }
    }
    selected
}

/// Visit effective dynamic names in precedence order, applying overrides last.
fn visit_root_key_schemas<'names, 'input: 'names, M: SchemaDataMapping<'input>>(
    schema: AvdDesignRootView<'names>,
    input: M,
    overrides: Option<&'names DynamicKeyOverrides>,
    mut visit: impl FnMut(&'names str, ArchivedSchemaId),
) {
    for (source, id, dynamic_schema) in schema.dynamic_keys() {
        if dynamic_schema
            .deprecation()
            .is_some_and(DeprecationView::removed)
        {
            continue;
        }
        if visit_dynamic_values(source, input, |key| visit(key, id)).is_none()
            && let Some(defaults) = schema.default_dynamic_keys(source)
        {
            defaults.for_each(|key| visit(key, id));
        }
    }
    if let Some(overrides) = overrides {
        for (concrete_key, source) in overrides {
            let Some((id, dynamic_schema)) = schema.dynamic_key(*source) else {
                continue;
            };
            if dynamic_schema
                .deprecation()
                .is_some_and(DeprecationView::removed)
            {
                continue;
            }
            visit(concrete_key, id);
        }
    }
}

/// Effective handling of a concrete dictionary key.
#[derive(Clone, Copy, Debug)]
pub enum KeyResolution<'store> {
    /// Validate the value against the selected schema.
    Schema(SchemaView<'store>),
    /// Validate custom structured configuration with relaxed validation.
    CustomSchema {
        /// Identifier of the selected EOS Config schema.
        schema_id: ArchivedSchemaId,
        /// Effective schema for the value.
        schema: SchemaView<'store>,
        /// Matched prefix length in bytes, used in replacement suggestions.
        prefix_length: usize,
    },
    /// Reject the key, for example when a target dictionary rejects a prefix suffix.
    Invalid,
    /// Accept a custom variable or another value that does not require validation.
    Allowed,
    /// An undeclared prefix suffix permitted by the target dictionary's unknown-key policy.
    UnknownCustomKey,
}

/// Resolves AVD Design root keys using dynamic candidates and ordered custom prefixes.
///
/// It can resolve keys that were not present in the input used to prepare it. Any record
/// of keys selected for a particular document is kept separately.
/// Equality is scoped to a single store, which contains one AVD Design root.
/// It compares the effective dynamic key mappings and the ordered prefixes.
#[derive(Debug)]
pub struct RootKeyResolver<'store, 'names> {
    schema: AvdDesignRootView<'store>,
    keys: HashMap<&'names str, ArchivedSchemaId>,
    prefixes: Vec<Cow<'names, str>>,
}

impl PartialEq for RootKeyResolver<'_, '_> {
    fn eq(&self, other: &Self) -> bool {
        ptr::eq(self.schema.store(), other.schema.store())
            && self.prefixes == other.prefixes
            && self.keys == other.keys
    }
}

impl Eq for RootKeyResolver<'_, '_> {}

impl Hash for RootKeyResolver<'_, '_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        ptr::hash(self.schema.store(), state);
        self.prefixes.hash(state);
        // Prefix order matters. The iteration order of the dynamic-key map does not.
        let mut keys: Vec<_> = self.keys.iter().collect();
        keys.sort_unstable_by_key(|(key, _)| *key);
        keys.hash(state);
    }
}

impl<'store> RootKeyResolver<'store, '_> {
    /// Return the AVD Design root that supplied the schemas for this resolver.
    pub fn schema(&self) -> AvdDesignRootView<'store> {
        self.schema
    }

    /// Look up a key using static, dynamic, then custom precedence.
    pub fn get(&self, key: &str) -> Option<KeyResolution<'store>> {
        self.schema
            .dict()
            .key(key)
            .map(KeyResolution::Schema)
            .or_else(|| {
                self.resolve_non_static(key)
                    .map(|(resolution, _)| resolution)
            })
    }

    /// Find a schema at a path using this resolver for the first key.
    pub fn schema_at_path(
        &self,
        path: &[String],
    ) -> Result<Option<SchemaView<'store>>, SchemaPathError> {
        let Some((key, rest)) = path.split_first() else {
            return Ok(Some(SchemaView::AvdDesignRoot(self.schema)));
        };
        match self.get(key) {
            Some(KeyResolution::Schema(schema) | KeyResolution::CustomSchema { schema, .. }) => {
                follow_path(schema, rest)
            }
            _ => Ok(None),
        }
    }

    /// Look up a key after static lookup has failed and record any selected schema
    /// in the caller's map for this document.
    pub fn select_non_static(
        &self,
        key: &str,
        selected: &mut ResolvedRootKeys,
    ) -> Option<KeyResolution<'store>> {
        let (resolution, id) = self.resolve_non_static(key)?;
        if let Some(id) = id
            && !selected.contains_key(key)
        {
            selected.insert(key.to_owned(), id);
        }
        Some(resolution)
    }

    /// Return the effective handling of a key and its schema ID, if a schema was selected.
    fn resolve_non_static(
        &self,
        key: &str,
    ) -> Option<(KeyResolution<'store>, Option<ArchivedSchemaId>)> {
        if let Some(&id) = self.keys.get(key) {
            return Some((
                KeyResolution::Schema(schema_view(self.schema.store(), id)),
                Some(id),
            ));
        }
        let resolution = self.schema.resolve_custom_key(&self.prefixes, key)?;
        let id = match resolution {
            KeyResolution::CustomSchema { schema_id, .. } => Some(schema_id),
            _ => None,
        };
        Some((resolution, id))
    }
}

impl<'store> AvdDesignRootView<'store> {
    /// Collect dynamic names and ordered custom prefixes from selector fields and schema defaults.
    ///
    /// The input can be a full document or a selector-only mapping. A present selector
    /// suppresses its default, and caller overrides take precedence over declared dynamic names.
    pub fn root_key_resolver<'names, 'input: 'names, M>(
        self,
        input: M,
        overrides: Option<&'names DynamicKeyOverrides>,
    ) -> RootKeyResolver<'store, 'names>
    where
        'store: 'names,
        M: SchemaDataMapping<'input>,
    {
        let mut keys = HashMap::new();
        visit_root_key_schemas(self, input, overrides, |key, id| {
            keys.insert(key, id);
        });
        RootKeyResolver {
            schema: self,
            keys,
            prefixes: custom_structured_configuration_prefixes(self.dict(), input).collect(),
        }
    }

    /// Resolve a custom structured configuration key against EOS Config.
    fn resolve_custom_key(
        self,
        prefixes: impl IntoIterator<Item = impl AsRef<str>>,
        key: &str,
    ) -> Option<KeyResolution<'store>> {
        if key == CUSTOM_STRUCTURED_CONFIGURATION_PREFIX {
            return None;
        }
        resolve_custom_structured_configuration_key(self.structured_config_schema(), prefixes, key)
    }
}

/// Read custom prefixes from the input field, falling back to its schema default only if absent.
///
/// Coerce scalar prefixes to strings and ignore unsupported values.
/// An empty list or a non-list value disables matching.
fn custom_structured_configuration_prefixes<'prefix, 'store: 'prefix, 'input: 'prefix, M>(
    schema: DictView<'store>,
    input: M,
) -> impl Iterator<Item = Cow<'prefix, str>>
where
    M: SchemaDataMapping<'input>,
{
    let input_value = input.get(CUSTOM_STRUCTURED_CONFIGURATION_PREFIX);
    let defaults = if input_value.is_none() {
        match schema
            .key(CUSTOM_STRUCTURED_CONFIGURATION_PREFIX)
            .and_then(SchemaView::default)
        {
            Some(SchemaValueView::List(values)) => Some(values),
            _ => None,
        }
    } else {
        None
    };
    let input_prefixes = input_value
        .into_iter()
        .filter_map(SchemaDataValue::as_sequence)
        .flat_map(|items| items.iter())
        .filter_map(|value| -> Option<Cow<'prefix, str>> { value.as_scalar_string() });
    let default_prefixes = defaults
        .into_iter()
        .flat_map(SchemaListValueView::iter)
        .filter_map(|value| -> Option<Cow<'prefix, str>> {
            match value {
                SchemaValueView::String(value) => Some(Cow::Borrowed(value)),
                SchemaValueView::I64(value) => Some(Cow::Owned(value.to_string())),
                SchemaValueView::U64(value) => Some(Cow::Owned(value.to_string())),
                SchemaValueView::Bool(value) => {
                    Some(Cow::Borrowed(if value { "True" } else { "False" }))
                }
                _ => None,
            }
        });
    input_prefixes.chain(default_prefixes)
}

/// Select the target schema for a concrete key by stripping configured prefixes in order.
///
/// Try overlapping prefixes in order until a declared EOS Config key is found.
/// Undeclared keys starting with `_`, before or after prefix removal, are allowed.
/// Other undeclared keys follow the target's unknown-key policy. Return `None` if no prefix matches.
fn resolve_custom_structured_configuration_key<'store>(
    target: DictView<'store>,
    prefixes: impl IntoIterator<Item = impl AsRef<str>>,
    key: &str,
) -> Option<KeyResolution<'store>> {
    let mut matched = false;
    let mut custom_variable = key.starts_with('_');
    for prefix in prefixes {
        let prefix = prefix.as_ref();
        if let Some(suffix) = key.strip_prefix(prefix) {
            matched = true;
            if let Some((schema_id, schema)) = target.key_with_id(suffix) {
                return Some(KeyResolution::CustomSchema {
                    schema_id,
                    schema,
                    prefix_length: prefix.len(),
                });
            }
            custom_variable |= suffix.starts_with('_');
        }
    }
    if !matched {
        return None;
    }
    if custom_variable {
        return Some(KeyResolution::Allowed);
    }
    Some(if target.allow_other_keys() {
        KeyResolution::UnknownCustomKey
    } else {
        KeyResolution::Invalid
    })
}

/// Visit concrete dynamic names in input order, including duplicates.
///
/// Missing sources return `None` to allow defaults. Present sources suppress defaults,
/// even when they supply no usable names.
fn visit_dynamic_values<'input, M>(
    source: DynamicKeySource,
    input: M,
    mut visit: impl FnMut(&'input str),
) -> Option<()>
where
    M: SchemaDataMapping<'input>,
{
    let [root_key, value_key] = source.components();
    let value = input.get(root_key)?;
    visit_dynamic_values_at_path(value, std::iter::once(value_key), &mut visit);
    Some(())
}

/// Visit string names and lists of strings at a path, branching over lists of dictionaries.
fn visit_dynamic_values_at_path<'input, 'path, V: SchemaDataValue<'input>>(
    value: V,
    mut path: impl Iterator<Item = &'path str> + Clone,
    visit: &mut impl FnMut(&'input str),
) {
    let Some(component) = path.next() else {
        if let Some(name) = value.as_str() {
            visit(name);
        } else if let Some(sequence) = value.as_sequence() {
            sequence
                .iter()
                .filter_map(SchemaDataValue::as_str)
                .for_each(visit);
        }
        return;
    };
    if let Some(child) = value
        .as_mapping()
        .and_then(|mapping| mapping.get(component))
    {
        visit_dynamic_values_at_path(child, path, visit);
    } else if let Some(sequence) = value.as_sequence() {
        for child in sequence
            .iter()
            .filter_map(|item| item.as_mapping().and_then(|mapping| mapping.get(component)))
        {
            visit_dynamic_values_at_path(child, path.clone(), visit);
        }
    }
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::*;

    #[test]
    fn supplied_map_preserves_static_precedence() {
        let store = navigation_store();
        let Some(SchemaView::AvdDesignRoot(root)) = store.get(crate::SchemaName::AvdDesign) else {
            panic!("AVD Design root")
        };
        let (id, _) = root.dynamic_key(DynamicKeySource::NetworkServices).unwrap();
        let map = ResolvedRootKeys::from_iter([("name".into(), id), ("selected".into(), id)]);
        assert!(matches!(
            store
                .get_schema_from_path_with_resolved_keys(
                    crate::SchemaName::AvdDesign,
                    &["name".into()],
                    &map
                )
                .unwrap(),
            Some(SchemaView::Str(_))
        ));
        assert!(matches!(
            store
                .get_schema_from_path_with_resolved_keys(
                    crate::SchemaName::AvdDesign,
                    &["selected".into()],
                    &map
                )
                .unwrap(),
            Some(SchemaView::Bool(_))
        ));
    }

    /// Separate documents can record selections from one prepared selector mapping.
    #[test]
    fn root_key_resolver_keeps_document_selections_separate() {
        let store = navigation_store();
        let Some(SchemaView::AvdDesignRoot(root)) = store.get(crate::SchemaName::AvdDesign) else {
            panic!("AVD Design root")
        };
        let selectors = json!({"network_services_keys": [{"name": "one"}, {"name": "two"}]});
        let resolver = root.root_key_resolver(selectors.as_object().unwrap(), None);
        let mut first = ResolvedRootKeys::new();
        let mut second = ResolvedRootKeys::new();
        for (key, selected) in [("one", &mut first), ("two", &mut second)] {
            assert!(matches!(
                resolver.select_non_static(key, selected),
                Some(KeyResolution::Schema(SchemaView::Bool(_)))
            ));
            assert_eq!(selected.len(), 1);
            assert!(selected.contains_key(key));
        }
        assert!(!first.contains_key("two"));
        assert!(!second.contains_key("one"));
        assert!(resolver.get("one").is_some() && resolver.get("two").is_some());
    }

    #[test]
    fn root_selections_are_recorded_only_when_visited() {
        let store = navigation_store();
        let Some(SchemaView::AvdDesignRoot(root)) = store.get(crate::SchemaName::AvdDesign) else {
            panic!("AVD Design root")
        };
        let input = json!({
            "network_services_keys": [{"name": "one"}, {"name": "absent"}, {"name": "two"}, {"name": "three"}],
            "three": null, "two": false, "one": true
        });
        let input = input.as_object().unwrap();
        let resolver = root.root_key_resolver(input, None);
        let mut selected = ResolvedRootKeys::new();
        assert!(resolver.get("one").is_some());
        assert!(resolver.select_non_static("two", &mut selected).is_some());
        assert!(resolver.select_non_static("two", &mut selected).is_some());
        assert!(
            resolver
                .select_non_static("unknown", &mut selected)
                .is_none()
        );
        assert!(resolver.select_non_static("three", &mut selected).is_some());
        assert!(resolver.get("one").is_some());
        assert_eq!(
            selected
                .keys()
                .map(String::as_str)
                .collect::<std::collections::BTreeSet<_>>(),
            std::collections::BTreeSet::from(["two", "three"])
        );
        let all_selected = resolve_root_keys(root, input, None);
        assert_eq!(
            all_selected
                .keys()
                .map(String::as_str)
                .collect::<std::collections::BTreeSet<_>>(),
            std::collections::BTreeSet::from(["three", "two", "one"])
        );
    }

    #[test]
    fn sparse_root_selections_release_unused_candidate_capacity() {
        let store = navigation_store();
        let Some(SchemaView::AvdDesignRoot(root)) = store.get(crate::SchemaName::AvdDesign) else {
            panic!("AVD Design root")
        };
        let overrides = DynamicKeyOverrides::from_iter(
            (0..4096).map(|index| (format!("tenant_{index}"), DynamicKeySource::NetworkServices)),
        );
        let input = json!({"tenant_4095": true});
        let resolver = root.root_key_resolver(input.as_object().unwrap(), Some(&overrides));
        for indices in [&[4095][..], &[4095, 64, 63, 0, 65][..]] {
            let mut selected = ResolvedRootKeys::new();
            for index in indices.iter().chain(indices) {
                assert!(matches!(
                    resolver.select_non_static(&format!("tenant_{index}"), &mut selected),
                    Some(KeyResolution::Schema(SchemaView::Bool(_)))
                ));
            }
            assert_eq!(selected.len(), indices.len());
            for index in indices {
                assert!(selected.contains_key(&format!("tenant_{index}")));
            }
            assert!(selected.capacity() < 16);
        }
    }

    fn navigation_store() -> Store {
        Store::from_json(
            &json!({
                "eos_config": {"type": "dict"},
                "avd_design": {
                    "type": "dict",
                    "keys": {"name": {"type": "str"}},
                    "dynamic_keys": {"network_services_keys.name": {"type": "bool"}}
                }
            })
            .to_string(),
        )
        .expect("navigation schema should compile")
    }

    fn avd_design_navigation_store() -> Store {
        Store::from_json(
            &json!({
                "eos_config": {"type": "dict"},
                "avd_design": {
                    "type": "dict",
                    "keys": {
                        "node_type_keys": {
                            "type": "list",
                            "primary_key": "key",
                            "default": [{"key": "l3leaf"}],
                            "items": {"type": "dict", "keys": {"key": {"type": "str"}}},
                        },
                        "connected_endpoints_keys": {
                            "type": "list",
                            "primary_key": "key",
                            "default": [{"key": "servers"}],
                            "items": {"type": "dict", "keys": {"key": {"type": "str"}}},
                        },
                        "network_services_keys": {
                            "type": "list",
                            "primary_key": "name",
                            "default": [{"name": "tenants"}],
                            "items": {"type": "dict", "keys": {"name": {"type": "str"}}},
                        },
                    },
                    "dynamic_keys": {
                        "node_type_keys.key": {
                            "type": "list",
                            "primary_key": "node",
                            "items": {"type": "dict", "keys": {"node": {"type": "str"}}},
                        },
                        "connected_endpoints_keys.key": {
                            "type": "list",
                            "primary_key": "name",
                            "items": {"type": "dict", "keys": {"name": {"type": "str"}}},
                        },
                        "network_services_keys.name": {
                            "type": "list",
                            "primary_key": "name",
                            "items": {"type": "dict", "keys": {"name": {"type": "str"}}},
                        },
                    },
                },
            })
            .to_string(),
        )
        .expect("AVD design navigation schema should compile")
    }

    #[test]
    fn schema_info_reports_all_types_and_unkeyed_lists() {
        let store = Store::from_json(
            &json!({
                "cv_deploy": {
                    "type": "dict",
                    "keys": {
                        "enabled": {"type": "bool"},
                        "count": {"type": "int"},
                        "name": {"type": "str"},
                        "settings": {"type": "dict"},
                        "values": {"type": "list", "items": {"type": "str"}},
                        "keyed": {
                            "type": "list", "primary_key": "name",
                            "items": {"type": "dict", "keys": {"name": {"type": "str"}}}
                        }
                    }
                }
            })
            .to_string(),
        )
        .unwrap();
        for (path, schema_type, primary_key) in [
            (vec![], "dict", None),
            (vec!["enabled"], "bool", None),
            (vec!["count"], "int", None),
            (vec!["name"], "str", None),
            (vec!["settings"], "dict", None),
            (vec!["values"], "list", None),
            (vec!["values", "0"], "str", None),
            (vec!["keyed"], "list", Some("name")),
            (vec!["keyed", "0"], "dict", None),
            (vec!["keyed", "0", "name"], "str", None),
        ] {
            let path = path.into_iter().map(ToOwned::to_owned).collect::<Vec<_>>();
            assert_eq!(
                store
                    .get_schema_info(crate::SchemaName::CvDeploy, &path, None)
                    .unwrap(),
                Some(SchemaInfo {
                    schema_type,
                    primary_key
                }),
                "path: {path:?}"
            );
        }
        for path in [vec!["missing"], vec!["keyed", "name"]] {
            let path = path.into_iter().map(ToOwned::to_owned).collect::<Vec<_>>();
            assert_eq!(
                store
                    .get_schema_info(crate::SchemaName::CvDeploy, &path, None)
                    .unwrap(),
                None
            );
        }
        assert!(matches!(
            store.get_schema_info(crate::SchemaName::EosDesignsFactsProtocol, &[], None),
            Err(SchemaPathError::InvalidSchemaName(_))
        ));
        assert!(matches!(
            store.get_schema_info(
                crate::SchemaName::CvDeploy,
                &["name".into(), "invalid".into()],
                None
            ),
            Err(SchemaPathError::InvalidTraversal)
        ));
    }

    #[test]
    fn schema_info_uses_defaults_only_without_resolved_keys() {
        let store = avd_design_navigation_store();
        for schema_name in ["avd_design", "eos_designs"] {
            let empty = ResolvedRootKeys::new();
            for (key, schema_type, primary_key) in [
                ("node_type_keys", "list", Some("key")),
                ("l3leaf", "list", Some("node")),
                ("servers", "list", Some("name")),
                ("tenants", "list", Some("name")),
            ] {
                let path = [key.into()];
                let expected = Some(SchemaInfo {
                    schema_type,
                    primary_key,
                });
                assert_eq!(
                    store
                        .get_schema_info(schema_name.parse().unwrap(), &path, None)
                        .unwrap(),
                    expected
                );
                assert_eq!(
                    store
                        .get_schema_info(schema_name.parse().unwrap(), &path, Some(&empty))
                        .unwrap(),
                    if key == "node_type_keys" {
                        expected
                    } else {
                        None
                    }
                );
            }
        }
    }

    #[test]
    fn schema_info_uses_custom_dynamic_defaults() {
        let store = Store::from_json(
            &json!({
                "eos_config": {"type": "dict"},
                "avd_design": {
                    "type": "dict",
                    "keys": {
                        "node_type_keys": {
                            "type": "list",
                            "default": [{"key": "custom_nodes"}],
                            "items": {"type": "dict", "keys": {"key": {"type": "str"}}}
                        },
                        "custom_node_type_keys": {
                            "type": "list", "$ref": "avd_design#/keys/node_type_keys"
                        }
                    },
                    "dynamic_keys": {
                        "custom_node_type_keys.key": {
                            "type": "list", "primary_key": "name",
                            "items": {"type": "dict", "keys": {"name": {"type": "str"}}}
                        }
                    }
                }
            })
            .to_string(),
        )
        .unwrap();
        assert_eq!(
            store
                .get_schema_info(crate::SchemaName::AvdDesign, &["custom_nodes".into()], None)
                .unwrap(),
            Some(SchemaInfo {
                schema_type: "list",
                primary_key: Some("name")
            })
        );
    }

    #[test]
    fn path_navigation_resolves_dynamic_keys_and_static_precedence() {
        let store = navigation_store();
        let data = json!({
            "network_services_keys": [{"name": "dynamic_name"}],
            "name": "configured"
        });
        assert!(matches!(
            store
                .get_schema_from_path(
                    crate::SchemaName::AvdDesign,
                    &["dynamic_name".into()],
                    &data,
                    None
                )
                .unwrap(),
            Some(SchemaView::Bool(_))
        ));
        assert!(matches!(
            store
                .get_schema_from_path(crate::SchemaName::AvdDesign, &["name".into()], &data, None)
                .unwrap(),
            Some(SchemaView::Str(_))
        ));
        let overrides =
            DynamicKeyOverrides::from_iter([("forced".into(), DynamicKeySource::NetworkServices)]);
        assert!(matches!(
            store
                .get_schema_from_path(
                    crate::SchemaName::AvdDesign,
                    &["forced".into()],
                    &data,
                    Some(&overrides)
                )
                .unwrap(),
            Some(SchemaView::Bool(_))
        ));
    }

    #[test]
    fn path_navigation_reports_invalid_roots_and_traversal() {
        let store = Store::from_json(
            r#"{
                "cv_deploy": {
                    "type": "dict",
                    "keys": {
                        "scalar": {"type": "str"},
                        "nested": {"type": "dict", "keys": {}},
                        "empty_list": {"type": "list"},
                        "list": {"type": "list", "items": {"type": "bool"}}
                    }
                }
            }"#,
        )
        .unwrap();
        let mapping = json!({});

        assert!(matches!(
            store.get_schema_from_path(crate::SchemaName::EosDesignsFactsProtocol, &[], &mapping, None),
            Err(SchemaPathError::InvalidSchemaName(name)) if name == crate::SchemaName::EosDesignsFactsProtocol
        ));
        assert!(matches!(
            store.get_schema_from_path(
                crate::SchemaName::CvDeploy,
                &["scalar".into()],
                &json!([]),
                None
            ),
            Err(SchemaPathError::ValueNotADict)
        ));
        assert!(matches!(
            store.get_schema_from_path(
                crate::SchemaName::CvDeploy,
                &["nested".into(), "missing".into()],
                &mapping,
                None,
            ),
            Ok(None)
        ));
        assert!(matches!(
            store.get_schema_from_path(
                crate::SchemaName::CvDeploy,
                &["empty_list".into(), "0".into()],
                &mapping,
                None,
            ),
            Ok(None)
        ));
        assert!(matches!(
            store.get_schema_from_path(
                crate::SchemaName::CvDeploy,
                &["list".into(), "not_an_index".into()],
                &mapping,
                None,
            ),
            Ok(None)
        ));
        assert!(matches!(
            store.get_schema_from_path(
                crate::SchemaName::CvDeploy,
                &["scalar".into(), "child".into()],
                &mapping,
                None,
            ),
            Err(SchemaPathError::InvalidTraversal)
        ));
    }

    #[test]
    fn dynamic_key_resolution_excludes_removed_and_invalid_overrides() {
        let store = Store::from_json(
            r#"{
                "eos_config": {"type": "dict"},
                "avd_design": {
                    "type": "dict",
                    "keys": {"fixed": {"type": "str"}},
                    "dynamic_keys": {
                        "node_type_keys.key": {"type": "bool"},
                        "custom_node_type_keys.key": {
                            "type": "bool",
                            "deprecation": {"warning": false, "removed": true}
                        }
                    }
                }
            }"#,
        )
        .unwrap();
        let Some(SchemaView::AvdDesignRoot(root)) = store.get(crate::SchemaName::AvdDesign) else {
            panic!("test root should be a dict")
        };
        let input = json!({
            "node_type_keys": [{"key": "live"}, {"key": "absent"}, {"key": "fixed"}, {"key": "fixed"}],
            "custom_node_type_keys": [{"key": "gone"}],
            "fixed": "static", "live": null, "forced": false, "forced_removed": true, "unknown": true
        });
        let overrides = DynamicKeyOverrides::from_iter([
            ("fixed".into(), DynamicKeySource::NodeTypes),
            ("forced".into(), DynamicKeySource::NodeTypes),
            ("absent_override".into(), DynamicKeySource::NodeTypes),
            ("forced_removed".into(), DynamicKeySource::CustomNodeTypes),
            ("unknown".into(), DynamicKeySource::NetworkServices),
        ]);

        let resolved = resolve_root_keys(
            root,
            input.as_object().expect("input should be a mapping"),
            Some(&overrides),
        );
        assert_eq!(resolved.len(), 2);
        assert!(resolved.contains_key("live"));
        assert!(resolved.contains_key("forced"));
        assert!(!resolved.contains_key("fixed"));
    }

    #[test]
    fn dynamic_values_preserve_order_and_explicit_empty_sources() {
        let input = json!({"node_type_keys": [
            {"key": ["first", 123, true, null, {}, ["ignored"]]},
            {"key": "last"},
            {"other": "ignored"},
            {"key": ["first", false, 1.5]},
        ]});
        let input = input.as_object().unwrap();
        let mut values = Vec::new();
        let mut collect = |name: &str| values.push(name.to_owned());
        assert_eq!(
            visit_dynamic_values(DynamicKeySource::NodeTypes, input, &mut collect),
            Some(())
        );
        assert_eq!(
            visit_dynamic_values(DynamicKeySource::NetworkServices, input, &mut collect),
            None
        );
        assert_eq!(values, ["first", "last", "first"]);
        for value in [
            json!([]),
            json!(false),
            json!(7),
            json!(1.0),
            json!({}),
            json!([{}]),
        ] {
            let empty_source = json!({"node_type_keys": value});
            assert_eq!(
                visit_dynamic_values(
                    DynamicKeySource::NodeTypes,
                    empty_source.as_object().unwrap(),
                    |_| panic!("unusable sources must not emit names"),
                ),
                Some(())
            );
        }
    }

    #[test]
    fn interned_root_views_keep_dynamic_key_scope() {
        let store = Store::from_json(r#"{"eos_config": {"type": "dict"},
            "avd_design": {"type": "dict", "keys": {
                "node_type_keys": {"type": "list", "items": {"type": "dict", "keys": {"key": {"type": "str"}}}}
            }, "dynamic_keys": {"node_type_keys.key": {"type": "bool"}}},
            "cv_deploy": {"type": "dict", "$ref": "avd_design#"}
        }"#).unwrap();
        assert_eq!(
            store.archived().roots.get(&crate::SchemaName::AvdDesign),
            store.archived().roots.get(&crate::SchemaName::CvDeploy)
        );
        for (root, resolves_dynamic) in [
            ("avd_design", true),
            ("eos_designs", true),
            ("cv_deploy", false),
        ] {
            let schema = store
                .get_schema_from_path(
                    root.parse().unwrap(),
                    &["dynamic".into()],
                    &json!({"node_type_keys": [{"key": "dynamic"}]}),
                    None,
                )
                .unwrap();
            assert_eq!(
                matches!(schema, Some(SchemaView::Bool(_))),
                resolves_dynamic
            );
        }
    }
    fn custom_structured_configuration_store() -> Store {
        Store::from_json(&json!({
            "avd_design": {
                "type": "dict",
                "$defs": {"prefixes": {"type": "list", "items": {"type": "str"}, "default": ["custom_", "custom_long_", 123, true]}},
                "keys": {
                    "custom_structured_configuration_prefix": {"type": "list", "$ref": "avd_design#/$defs/prefixes"},
                    "custom_number": {"type": "bool"}
                },
                "dynamic_keys": {"network_services_keys.name": {"type": "str"}}
            },
            "cv_deploy": {"type": "dict", "$ref": "avd_design#"},
            "eos_config": {"type": "dict", "keys": {"number": {"type": "int"}, "other": {"type": "int"}}}
        }).to_string()).unwrap()
    }

    #[test]
    fn custom_structured_configuration_navigation_uses_defaults_coercion_and_precedence() {
        let store = custom_structured_configuration_store();
        for (input, key, expected_type) in [
            (json!({}), "custom_number", "bool"),
            (json!({}), "custom_other", "int"),
            (json!({}), "custom_long_other", "int"),
            (json!({}), "123other", "int"),
            (json!({}), "Trueother", "int"),
            (
                json!({"custom_structured_configuration_prefix": [77]}),
                "77other",
                "int",
            ),
            (
                json!({"custom_structured_configuration_prefix": [1.5]}),
                "1.5other",
                "int",
            ),
            (
                json!({"network_services_keys": [{"name": "custom_other"}]}),
                "custom_other",
                "str",
            ),
        ] {
            let schema = store
                .get_schema_from_path(crate::SchemaName::AvdDesign, &[key.into()], &input, None)
                .unwrap()
                .unwrap();
            assert_eq!(
                match schema {
                    SchemaView::Bool(_) => "bool",
                    SchemaView::Int(_) => "int",
                    SchemaView::Str(_) => "str",
                    _ => "unexpected",
                },
                expected_type
            );
        }
        assert_eq!(
            store
                .get_schema_info(crate::SchemaName::AvdDesign, &["123other".into()], None)
                .unwrap(),
            Some(SchemaInfo {
                schema_type: "int",
                primary_key: None
            })
        );
        let overrides = DynamicKeyOverrides::from_iter([(
            "custom_other".into(),
            DynamicKeySource::NetworkServices,
        )]);
        assert!(matches!(
            store
                .get_schema_from_path(
                    crate::SchemaName::AvdDesign,
                    &["custom_other".into()],
                    &json!({}),
                    Some(&overrides)
                )
                .unwrap(),
            Some(SchemaView::Str(_))
        ));
    }

    #[test]
    fn custom_structured_configuration_navigation_is_scoped_and_respects_empty_sources() {
        let store = custom_structured_configuration_store();
        for prefixes in [json!([]), json!(null), json!("custom_"), json!([77])] {
            let input = json!({"custom_structured_configuration_prefix": prefixes});
            assert!(
                store
                    .get_schema_from_path(
                        crate::SchemaName::AvdDesign,
                        &["custom_other".into()],
                        &input,
                        None
                    )
                    .unwrap()
                    .is_none()
            );
        }
        for (root, key) in [
            (crate::SchemaName::CvDeploy, "custom_other"),
            (crate::SchemaName::EosConfig, "custom_other"),
            (crate::SchemaName::AvdDesign, "custom_unknown"),
            (crate::SchemaName::AvdDesign, "custom_"),
        ] {
            assert!(
                store
                    .get_schema_from_path(root, &[key.into()], &json!({}), None)
                    .unwrap()
                    .is_none()
            );
        }
    }

    #[test]
    fn interned_root_views_keep_custom_configuration_scope() {
        let store = Store::from_json(r#"{
            "avd_design": {"type": "dict", "keys": {
                "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}, "default": ["custom_"]}
            }, "dynamic_keys": {"node_type_keys.key": {"type": "bool"}}},
            "cv_deploy": {"type": "dict", "$ref": "avd_design#"},
            "eos_config": {"type": "dict", "keys": {"number": {"type": "int"}}}
        }"#).unwrap();
        assert_eq!(
            store.archived().roots.get(&crate::SchemaName::AvdDesign),
            store.archived().roots.get(&crate::SchemaName::CvDeploy)
        );
        for (root, matches) in [
            (crate::SchemaName::AvdDesign, true),
            (crate::SchemaName::CvDeploy, false),
        ] {
            let schema = store
                .get_schema_from_path(root, &["custom_number".into()], &json!({}), None)
                .unwrap();
            assert_eq!(matches!(schema, Some(SchemaView::Int(_))), matches);
            let dynamic = store
                .get_schema_from_path(
                    root,
                    &["dynamic".into()],
                    &json!({"node_type_keys": [{"key": "dynamic"}]}),
                    None,
                )
                .unwrap();
            assert_eq!(matches!(dynamic, Some(SchemaView::Bool(_))), matches);
        }
    }
}
