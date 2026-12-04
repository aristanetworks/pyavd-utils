// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Data-path traversal and dynamic-key resolution over compiled schema views.
//!
//! Static keys and list items can be followed without input data. Dynamic dictionary keys are
//! different: their concrete names come from values elsewhere in the input document, schema
//! defaults, and optional caller overrides. Their document-specific selections can be retained
//! in a [`ResolvedRootKeys`] and reused for navigation without inspecting the input again.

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
use crate::UnsupportedDynamicKeySource;

/// Owned non-static root-key schema selections for one document.
///
/// Each concrete key maps to its source and effective schema identifier. Use these records
/// with the same schema store and root that produced them. They contain selected names even
/// when their payload is absent or null;
/// static keys take precedence and are excluded. Nested dynamic keys are not represented.
pub type ResolvedRootKeys = OrderMap<String, ResolvedRootKey>;

/// How a non-static root key selected its schema.
///
/// This describes schema selection only. Unknown keys that are allowed or invalid have no
/// schema selection and are not represented here.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RootKeySource {
    /// A concrete name selected through an AVD dynamic-key declaration.
    Dynamic(DynamicKeySource),
}

/// Owned schema selection for a concrete non-static root key.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ResolvedRootKey {
    /// How this root key selected its schema.
    pub source: RootKeySource,
    /// Effective target in the schema store that produced the result.
    pub schema_id: SchemaId,
}

/// A concrete root key's source and borrowed effective target schema.
///
/// The schema borrows its store. Keeping the source with it lets validation use the target
/// directly and retain metadata without resolving the source again.
#[derive(Clone, Copy, Debug)]
pub struct RootKeyMatch<'a> {
    /// How this root key selected its schema.
    pub source: RootKeySource,
    /// Effective schema used to validate the selected concrete key.
    pub schema: SchemaView<'a>,
}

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
    /// With resolved keys, navigate directly from validation's recorded schema identifiers.
    /// An empty map disables dynamic resolution. Without a map, retain empty-input lookup:
    /// For `avd_design`, empty `node_type_keys`, `connected_endpoints_keys`, and
    /// `network_services_keys` lists suppress the corresponding dynamic-key defaults.
    /// Numeric path components traverse list items.
    pub fn get_schema_info(
        &self,
        schema_name: crate::SchemaName,
        data_path: &[String],
        resolved_root_keys: Option<&ResolvedRootKeys>,
    ) -> Result<Option<SchemaInfo<'_>>, SchemaPathError> {
        let view = if let Some(resolved_root_keys) = resolved_root_keys {
            self.get_schema_from_path_with_resolved_keys(
                schema_name,
                data_path,
                resolved_root_keys,
            )?
        } else {
            let empty_data = if schema_name == "avd_design" {
                serde_json::json!({
                    "node_type_keys": [],
                    "connected_endpoints_keys": [],
                    "network_services_keys": [],
                })
            } else {
                serde_json::Value::Object(serde_json::Map::new())
            };
            self.get_schema_from_path(schema_name, data_path, &empty_data, None)?
        };
        let Some(view) = view else {
            return Ok(None);
        };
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
    /// still take precedence. Out-of-range identifiers and removed dynamic schemas do not resolve.
    /// The records must come from validation against the same schema store and root.
    pub fn get_schema_from_path_with_resolved_keys(
        &self,
        schema_name: &str,
        data_path: &[String],
        resolved_root_keys: &ResolvedRootKeys,
    ) -> Result<Option<SchemaView<'_>>, SchemaPathError> {
        let root = self
            .get(schema_name)
            .ok_or_else(|| SchemaPathError::InvalidSchemaName(schema_name.to_owned()))?;
        let Some((root_key, path)) = data_path.split_first() else {
            return Ok(Some(root));
        };
        let SchemaView::Dict(root) = root else {
            return Err(SchemaPathError::SchemaNotDict);
        };
        let schema = root.key(root_key).or_else(|| {
            self.schema(resolved_root_keys.get(root_key)?.schema_id)
                .filter(|schema| !schema.deprecation().is_some_and(DeprecationView::removed))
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
        view = if let Some(static_schema) = root_schema.key(root_key) {
            static_schema
        } else {
            let dynamic_keys = resolve_root_key_matches(root_schema, input, dynamic_key_overrides)
                .map_err(SchemaPathError::UnsupportedDynamicKeySource)?;
            let Some(dynamic_schema) = dynamic_keys.get(root_key).copied() else {
                return Ok(None);
            };
            dynamic_schema.schema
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
            SchemaView::Bool(_) | SchemaView::Int(_) | SchemaView::Str(_) => {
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
    /// A schema declares an unsupported root dynamic-key source.
    #[display("{_0}")]
    UnsupportedDynamicKeySource(UnsupportedDynamicKeySource),
}

/// Resolve non-static root keys to borrowed schema selections.
///
/// Dynamic declarations supply the currently supported selections.
/// Input values take precedence over schema defaults. Caller overrides are
/// applied last. Removed dynamic-key schemas are excluded.
/// Unsupported active source paths return an error, even when no payload is present.
pub fn resolve_root_key_matches<'store, 'input, M>(
    schema: DictView<'store>,
    input: M,
    overrides: Option<&DynamicKeyOverrides>,
) -> Result<OrderMap<String, RootKeyMatch<'store>>, UnsupportedDynamicKeySource>
where
    M: SchemaDataMapping<'input>,
{
    resolve_root_keys_with(schema, input, overrides, |source, schema| RootKeyMatch {
        source,
        schema,
    })
}

/// Resolve concrete keys directly to owned schema selections.
///
/// Validation can use these identifiers to find the effective schemas, then retain the same
/// map as metadata without allocating a second map. The identifiers belong to this schema's store.
pub fn resolve_root_keys<'store, 'input, M>(
    schema: DictView<'store>,
    input: M,
    overrides: Option<&DynamicKeyOverrides>,
) -> Result<ResolvedRootKeys, UnsupportedDynamicKeySource>
where
    M: SchemaDataMapping<'input>,
{
    resolve_root_keys_with(schema, input, overrides, |source, schema| ResolvedRootKey {
        source,
        schema_id: schema.id(),
    })
}

fn resolve_root_keys_with<'store, 'input, M, T, F>(
    schema: DictView<'store>,
    input: M,
    overrides: Option<&DynamicKeyOverrides>,
    select: F,
) -> Result<OrderMap<String, T>, UnsupportedDynamicKeySource>
where
    M: SchemaDataMapping<'input>,
    T: Copy,
    F: Fn(RootKeySource, SchemaView<'store>) -> T,
{
    let mut resolved = OrderMap::new();
    for (path, dynamic_schema) in schema.dynamic_keys() {
        if dynamic_schema
            .deprecation()
            .is_some_and(DeprecationView::removed)
        {
            continue;
        }
        let source = RootKeySource::Dynamic(DynamicKeySource::try_from(path)?);
        let values = dynamic_values_at_path(path, input);
        let defaults = if values.is_none() {
            schema.default_dynamic_keys(path)
        } else {
            None
        };
        let selection = select(source, dynamic_schema);
        for key in values
            .into_iter()
            .flatten()
            .chain(defaults.into_iter().flatten().map(ToOwned::to_owned))
        {
            resolved.insert(key, selection);
        }
    }
    if let Some(overrides) = overrides {
        for (concrete_key, source) in overrides {
            let Some(dynamic_schema) = schema.dynamic_key(source.path()) else {
                continue;
            };
            if dynamic_schema
                .deprecation()
                .is_some_and(DeprecationView::removed)
            {
                continue;
            }
            resolved.insert(
                concrete_key.clone(),
                select(RootKeySource::Dynamic(*source), dynamic_schema),
            );
        }
    }
    Ok(resolved)
}

/// Concrete dynamic names for the AVD Design root, alongside its borrowed static keys.
#[derive(Debug)]
pub struct ResolvedKeys<'store> {
    schema: DictView<'store>,
    keys: OrderMap<String, SchemaView<'store>>,
}

impl<'store> ResolvedKeys<'store> {
    /// Look up a concrete key, preferring static keys over dynamic names.
    #[inline]
    pub fn get(&self, key: &str) -> Option<SchemaView<'store>> {
        self.schema.key(key).or_else(|| self.keys.get(key).copied())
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
        ResolvedKeys {
            schema: self.dict(),
            keys: resolve_dynamic_keys(self, input, overrides),
        }
    }
}

/// Read string dynamic names at a dotted path, preserving input order and duplicates.
///
/// Return `None` only when the source root is absent, allowing schema-default fallback.
/// A present root with no reachable string values returns `Some` with no names, so
/// missing descendants and unusable sources preserve the input's suppression of defaults.
fn dynamic_values_at_path<'input, M>(key_path: &str, input: M) -> Option<Vec<String>>
where
    M: SchemaDataMapping<'input>,
{
    let mut path = key_path.split('.');
    let value = input.get(path.next()?)?;
    let mut values = Vec::new();
    collect_dynamic_values(value, path, &mut values);
    Some(values)
}

/// Collect string names and lists of strings at a path, branching over lists of dictionaries.
fn collect_dynamic_values<'input, 'path, V: SchemaDataValue<'input>>(
    value: V,
    mut path: impl Iterator<Item = &'path str> + Clone,
    values: &mut Vec<String>,
) {
    let Some(component) = path.next() else {
        if let Some(name) = value.as_str() {
            values.push(name.to_owned());
        } else if let Some(sequence) = value.as_sequence() {
            values.extend(
                sequence
                    .iter()
                    .filter_map(SchemaDataValue::as_str)
                    .map(ToOwned::to_owned),
            );
        }
        return;
    };
    if let Some(child) = value
        .as_mapping()
        .and_then(|mapping| mapping.get(component))
    {
        collect_dynamic_values(child, path, values);
    } else if let Some(sequence) = value.as_sequence() {
        for child in sequence
            .iter()
            .filter_map(|item| item.as_mapping().and_then(|mapping| mapping.get(component)))
        {
            collect_dynamic_values(child, path.clone(), values);
        }
    }
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::*;

    #[test]
    fn supplied_map_cannot_override_static_keys_or_resolve_removed_schemas() {
        let store = Store::from_json(r#"{"test":{"type":"dict","keys":{"fixed":{"type":"str"}},"dynamic_keys":{"connected_endpoints_keys.key":{"type":"str","deprecation":{"warning":false,"removed":true}}}}}"#).unwrap();
        let Some(SchemaView::Dict(root)) = store.get("test") else {
            panic!("dictionary root")
        };
        let removed = root
            .dynamic_key(DynamicKeySource::ConnectedEndpoints.path())
            .unwrap();
        let map = [
            (
                "fixed".into(),
                ResolvedRootKey {
                    source: RootKeySource::Dynamic(DynamicKeySource::ConnectedEndpoints),
                    schema_id: removed.id(),
                },
            ),
            (
                "removed".into(),
                ResolvedRootKey {
                    source: RootKeySource::Dynamic(DynamicKeySource::ConnectedEndpoints),
                    schema_id: removed.id(),
                },
            ),
            (
                "unknown".into(),
                ResolvedRootKey {
                    source: RootKeySource::Dynamic(DynamicKeySource::NodeTypes),
                    schema_id: SchemaId::Dict(u32::MAX),
                },
            ),
        ]
        .into_iter()
        .collect();
        assert_eq!(
            store
                .get_schema_info("test", &["fixed".into()], Some(&map))
                .unwrap()
                .unwrap()
                .schema_type,
            "str"
        );
        for name in ["removed", "unknown"] {
            assert!(
                store
                    .get_schema_info("test", &[name.into()], Some(&map))
                    .unwrap()
                    .is_none()
            );
        }
    }

    fn navigation_store() -> Store {
        Store::from_json(
            &json!({
                "eos_config": {"type": "dict"},
                "avd_design": {
                    "type": "dict",
                    "keys": {"name": {"type": "str"}},
                    "dynamic_keys": {"node_type_keys.key": {"type": "bool"}}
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
                    .get_schema_info(crate::SchemaName::CvDeploy, &path)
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
                    .get_schema_info(crate::SchemaName::CvDeploy, &path)
                    .unwrap(),
                None
            );
        }
        assert!(matches!(
            store.get_schema_info(crate::SchemaName::EosDesignsFactsProtocol, &[]),
            Err(SchemaPathError::InvalidSchemaName(_))
        ));
        assert!(matches!(
            store.get_schema_info(
                crate::SchemaName::CvDeploy,
                &["name".into(), "invalid".into()]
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
                    .get_schema_info(schema_name.parse().unwrap(), &["node_type_keys".into()])
                    .unwrap(),
                Some(SchemaInfo {
                    schema_type: "list",
                    primary_key: Some("key")
                })
            );

            for dynamic_key in ["l3leaf", "servers", "tenants"] {
                assert_eq!(
                    store
                        .get_schema_info(schema_name.parse().unwrap(), &[dynamic_key.into()])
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
                .get_schema_info(crate::SchemaName::AvdDesign, &["custom_nodes".into()])
                .unwrap(),
            Some(SchemaInfo {
                schema_type: "list",
                primary_key: Some("name")
            })
        );
        // A supplied map is authoritative, including an empty one: no defaults are resolved.
        assert!(
            store
                .get_schema_info(
                    "avd_design",
                    &["custom_nodes".into()],
                    Some(&ResolvedRootKeys::default()),
                )
                .unwrap()
                .is_none()
        );
    }

    #[test]
    fn path_navigation_resolves_dynamic_keys_and_static_precedence() {
        let store = navigation_store();
        let data = json!({"node_type_keys": [{"key": "dynamic_name"}], "name": "configured"});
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
            DynamicKeyOverrides::from_iter([("forced".into(), DynamicKeySource::NodeTypes)]);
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
    fn dynamic_key_resolution_retains_source_and_target_without_input_owners() {
        let store = Store::from_json(
            r#"{
            "test": {
                "type": "dict",
                "dynamic_keys": {
                    "node_type_keys.key": {"type": "bool"},
                    "custom_node_type_keys.key": {"type": "bool"}
                }
            }
        }"#,
        )
        .unwrap();
        let Some(SchemaView::Dict(root)) = store.get("test") else {
            panic!("test root should be a dict")
        };
        let resolved = {
            let input = json!({"node_type_keys": [{"key": "one"}, {"key": "shared"}], "custom_node_type_keys": [{"key": "two"}, {"key": "shared"}]});
            let overrides = DynamicKeyOverrides::from_iter([
                ("forced".into(), DynamicKeySource::NodeTypes),
                ("shared".into(), DynamicKeySource::NodeTypes),
            ]);
            resolve_root_key_matches(root, input.as_object().unwrap(), Some(&overrides)).unwrap()
        };
        assert_eq!(
            resolved["one"].source,
            RootKeySource::Dynamic(DynamicKeySource::NodeTypes)
        );
        assert_eq!(
            resolved["two"].source,
            RootKeySource::Dynamic(DynamicKeySource::CustomNodeTypes)
        );
        assert_eq!(
            resolved["shared"].source,
            RootKeySource::Dynamic(DynamicKeySource::NodeTypes)
        );
        assert_eq!(
            resolved["forced"].source,
            RootKeySource::Dynamic(DynamicKeySource::NodeTypes)
        );
        for target in resolved.values() {
            assert!(matches!(target.schema, SchemaView::Bool(_)));
        }
    }

    #[test]
    fn dynamic_key_resolution_excludes_removed_and_invalid_overrides() {
        let store = Store::from_json(
            r#"{
                "eos_config": {"type": "dict"},
                "avd_design": {
                    "type": "dict",
                    "dynamic_keys": {
                        "node_type_keys.key": {"type": "bool"},
                        "connected_endpoints_keys.key": {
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
        let input = json!({"node_type_keys": [{"key": "live"}], "connected_endpoints_keys": [{"key": "gone"}]});
        let overrides = DynamicKeyOverrides::from_iter([
            ("forced".into(), DynamicKeySource::NodeTypes),
            (
                "forced_removed".into(),
                DynamicKeySource::ConnectedEndpoints,
            ),
            ("undeclared".into(), DynamicKeySource::NetworkServices),
        ]);

        let resolved = resolve_root_key_matches(
            root,
            input.as_object().expect("input should be a mapping"),
            Some(&overrides),
        )
        .unwrap();
        assert_eq!(
            resolved.keys().map(String::as_str).collect::<Vec<_>>(),
            ["live", "forced"]
        );
    }

    #[test]
    fn dynamic_values_preserve_order_and_explicit_empty_sources() {
        let input = json!({"source": {"groups": [
            {"names": ["first", 123, true, null, {}, ["ignored"]]},
            {"names": "last"},
            {"other": "ignored"},
            {"names": ["first", false, 1.5]},
        ], "empty": [], "invalid": false, "integer": 7, "float": 1.0}});
        let input = input.as_object().unwrap();
        assert_eq!(
            dynamic_values_at_path("source.groups.names", input).unwrap(),
            ["first", "last", "first"]
        );
        for path in [
            "source.empty.names",
            "source.invalid.names",
            "source.invalid",
            "source.integer",
            "source.float",
            "source.missing",
        ] {
            assert_eq!(dynamic_values_at_path(path, input), Some(Vec::new()));
        }
        assert_eq!(dynamic_values_at_path("missing.names", input), None);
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
