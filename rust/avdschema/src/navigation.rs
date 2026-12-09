// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Data-path traversal and dynamic-key resolution over compiled schema views.
//!
//! Static keys and list items can be followed without input data. Dynamic dictionary keys are
//! different: their concrete names come from values elsewhere in the input document, schema
//! defaults, and optional caller overrides, so they are resolved for each operation rather than
//! archived in [`Store`].

use std::collections::HashMap;

use ordermap::OrderMap;
use schema_data::SchemaDataMapping;
use schema_data::SchemaDataSequence as _;
use schema_data::SchemaDataValue;

use crate::AvdDesignRootView;
use crate::DeprecationView;
use crate::DictView;
use crate::DynamicKeyOverrides;
use crate::DynamicKeySource;
use crate::SchemaId;
use crate::SchemaView;
use crate::Store;

/// Owned non-static root-key schema selections for one document.
///
/// Each input key maps to the schema used to validate it. Use this map with the same store
/// and root that produced it. Static keys and absent input keys are excluded.
pub type ResolvedRootKeys = HashMap<String, SchemaId>;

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
    /// Recorded selections resolve non-static keys without the input document. An empty map
    /// disables dynamic lookup. Without a map, lookup uses empty input and schema defaults.
    /// For `avd_design`, empty `node_type_keys`, `connected_endpoints_keys`, and
    /// `network_services_keys` lists suppress the corresponding dynamic-key defaults.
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
            let empty_data = if schema_name == crate::SchemaName::AvdDesign {
                serde_json::json!({"node_type_keys": [], "connected_endpoints_keys": [], "network_services_keys": []})
            } else {
                serde_json::json!({})
            };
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
    /// still take precedence. Out-of-range identifiers do not resolve.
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
            self.schema(*resolved_root_keys.get(root_key)?)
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
                self.schema(selected?)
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

/// Resolve dynamic keys present in the input to their effective schemas.
///
/// Input values take precedence over schema defaults. Defaults are used only when the
/// source root is absent; present sources with no usable values suppress them. Caller
/// overrides are applied last. Removed dynamic-key schemas are excluded.
pub fn resolve_root_keys<'input, M: SchemaDataMapping<'input>>(
    schema: AvdDesignRootView<'_>,
    input: M,
    overrides: Option<&DynamicKeyOverrides>,
) -> ResolvedRootKeys {
    let mut resolved = schema.resolve_keys(input, overrides);
    let dict = schema.dict();
    for key in input.keys() {
        if dict.key(key.as_ref()).is_none() {
            resolved.select_non_static(key.as_ref());
        }
    }
    resolved.into_root_keys()
}

/// Visit effective dynamic names in precedence order, applying overrides last.
fn visit_root_key_schemas<'input, M: SchemaDataMapping<'input>>(
    schema: AvdDesignRootView<'_>,
    input: M,
    overrides: Option<&DynamicKeyOverrides>,
    mut visit: impl FnMut(&str, SchemaId),
) {
    for (source, id, dynamic_schema) in schema.dynamic_keys() {
        if dynamic_schema
            .deprecation()
            .is_some_and(DeprecationView::removed)
        {
            continue;
        }
        let mut visit_name = |key: &str| visit(key, id);
        if visit_dynamic_values(source, input, &mut visit_name).is_none()
            && let Some(defaults) = schema.default_dynamic_keys(source)
        {
            defaults.for_each(visit_name);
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

/// Concrete dynamic names for the AVD Design root, alongside its borrowed static keys.
#[derive(Debug)]
pub struct ResolvedKeys<'store> {
    schema: DictView<'store>,
    store: &'store Store,
    keys: OrderMap<String, SchemaId>,
    // One bit per candidate, allocated on the first match.
    matched: Vec<u64>,
}

impl<'store> ResolvedKeys<'store> {
    /// Return the schemas selected while visiting input keys.
    #[expect(
        clippy::as_conversions,
        reason = "The set-bit count of a u64 is at most 64 and fits usize on every target."
    )]
    pub fn into_root_keys(self) -> ResolvedRootKeys {
        if self.matched.is_empty() {
            return ResolvedRootKeys::new();
        }
        let selected_count = self
            .matched
            .iter()
            .map(|word| word.count_ones() as usize)
            .sum();
        let entries = self.keys.into_iter();
        let mut selected = ResolvedRootKeys::with_capacity(selected_count);
        for (index, (key, id)) in entries.enumerate() {
            if self
                .matched
                .get(index >> 6)
                .is_some_and(|word| word & (1_u64 << (index & 63)) != 0)
            {
                selected.insert(key, id);
            }
        }
        selected
    }

    /// Look up a concrete key, preferring static keys over dynamic names.
    #[inline]
    pub fn get(&self, key: &str) -> Option<SchemaView<'store>> {
        self.schema.key(key).or_else(|| self.get_non_static(key))
    }

    /// Look up a resolved key after static lookup has failed.
    #[inline]
    pub fn get_non_static(&self, key: &str) -> Option<SchemaView<'store>> {
        self.keys.get(key).and_then(|id| self.store.schema(*id))
    }

    /// Record the schema for an input key after static lookup has failed.
    #[inline]
    pub fn select_non_static(&mut self, key: &str) -> Option<SchemaView<'store>> {
        let (index, _, &id) = self.keys.get_full(key)?;
        if self.matched.is_empty() {
            self.matched.resize(self.keys.len().div_ceil(64), 0);
        }
        *self.matched.get_mut(index >> 6)? |= 1_u64 << (index & 63);
        self.store.schema(id)
    }
}

impl<'store> AvdDesignRootView<'store> {
    /// Resolve dynamic names from input values, schema defaults, and caller overrides.
    pub fn resolve_keys<'input, M>(
        self,
        input: M,
        overrides: Option<&DynamicKeyOverrides>,
    ) -> ResolvedKeys<'store>
    where
        M: SchemaDataMapping<'input>,
    {
        let mut keys = OrderMap::new();
        visit_root_key_schemas(self, input, overrides, |key, id| {
            keys.insert(key.to_owned(), id);
        });
        ResolvedKeys {
            schema: self.dict(),
            store: self.store(),
            keys,
            matched: Vec::new(),
        }
    }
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
    fn supplied_map_preserves_static_precedence_and_checks_identifier_bounds() {
        let store = navigation_store();
        let map = ResolvedRootKeys::from_iter([
            ("name".into(), SchemaId::Bool(0)),
            ("invalid".into(), SchemaId::Bool(u32::MAX)),
        ]);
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
        assert!(
            store
                .get_schema_from_path_with_resolved_keys(
                    crate::SchemaName::AvdDesign,
                    &["invalid".into()],
                    &map
                )
                .unwrap()
                .is_none()
        );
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
        assert!(root.resolve_keys(input, None).into_root_keys().is_empty());
        let mut resolved = root.resolve_keys(input, None);
        assert!(resolved.get("one").is_some());
        assert!(resolved.select_non_static("two").is_some());
        assert!(resolved.select_non_static("two").is_some());
        assert!(resolved.select_non_static("unknown").is_none());
        assert!(resolved.select_non_static("three").is_some());
        assert!(resolved.get("one").is_some());
        let selected = resolved.into_root_keys();
        assert_eq!(
            selected
                .keys()
                .map(String::as_str)
                .collect::<std::collections::BTreeSet<_>>(),
            std::collections::BTreeSet::from(["two", "three"])
        );
        let mut all_selected = root.resolve_keys(input, None);
        for key in ["three", "two", "one", "three"] {
            assert!(all_selected.select_non_static(key).is_some());
        }
        assert_eq!(
            all_selected
                .into_root_keys()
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
        for indices in [&[4095][..], &[4095, 64, 63, 0, 65][..]] {
            let mut resolved = root.resolve_keys(input.as_object().unwrap(), Some(&overrides));
            for index in indices.iter().chain(indices) {
                assert!(matches!(
                    resolved.select_non_static(&format!("tenant_{index}")),
                    Some(SchemaView::Bool(_))
                ));
            }
            let selected = resolved.into_root_keys();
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
    fn schema_info_supports_avd_design_static_paths_without_dynamic_defaults() {
        let store = avd_design_navigation_store();
        for schema_name in ["avd_design", "eos_designs"] {
            assert_eq!(
                store
                    .get_schema_info(
                        schema_name.parse().unwrap(),
                        &["node_type_keys".into()],
                        None
                    )
                    .unwrap(),
                Some(SchemaInfo {
                    schema_type: "list",
                    primary_key: Some("key")
                })
            );

            for dynamic_key in ["l3leaf", "servers", "tenants"] {
                assert_eq!(
                    store
                        .get_schema_info(schema_name.parse().unwrap(), &[dynamic_key.into()], None)
                        .unwrap(),
                    None
                );
            }
        }
    }

    #[test]
    fn schema_info_preserves_defaults_outside_original_blank_overrides() {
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
        let store = Store::from_json(r#"{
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
}
