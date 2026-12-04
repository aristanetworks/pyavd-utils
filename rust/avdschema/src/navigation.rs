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
    /// Other schema-default resolution follows the existing navigation rules.
    /// Numeric path components traverse list items.
    pub fn get_schema_info(
        &self,
        schema_name: &str,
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
            SchemaView::Dict(_) => ("dict", None),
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
    /// Dynamic keys are resolved at the root dictionary from the supplied
    /// data and optional caller overrides. Nested dynamic keys are not
    /// supported, matching the existing path-helper contract.
    pub fn get_schema_from_path<'store, 'input, V>(
        &'store self,
        schema_name: &str,
        data_path: &[String],
        data_value: V,
        dynamic_key_overrides: Option<&DynamicKeyOverrides>,
    ) -> Result<Option<SchemaView<'store>>, SchemaPathError>
    where
        V: SchemaDataValue<'input>,
    {
        let Some(mut view) = self.get(schema_name) else {
            return Err(SchemaPathError::InvalidSchemaName(schema_name.to_owned()));
        };
        let mut path = data_path.iter();
        let Some(root_key) = path.next() else {
            return Ok(Some(view));
        };
        let SchemaView::Dict(root_schema) = view else {
            return Err(SchemaPathError::SchemaNotDict);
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
    InvalidSchemaName(String),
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

fn dynamic_values_at_path<'input, M>(key_path: &str, input: M) -> Option<Vec<String>>
where
    M: SchemaDataMapping<'input>,
{
    let mut path = key_path.split('.');
    path.next()
        .and_then(|root_key| input.get(root_key).map(|value| (root_key, value)))
        .map(|(root_key, value)| {
            value
                .walk(path, Some(&mut vec![root_key.to_owned()]))
                .into_values()
                .flat_map(|value| {
                    if let Some(string) = value.as_str() {
                        return vec![string.to_owned()];
                    }
                    value
                        .as_sequence()
                        .map(|items| {
                            items
                                .iter()
                                .filter_map(|item| item.as_str().map(ToOwned::to_owned))
                                .collect()
                        })
                        .unwrap_or_default()
                })
                .collect()
        })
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
                "test": {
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
                "test": {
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
                store.get_schema_info("test", &path, None).unwrap(),
                Some(SchemaInfo {
                    schema_type,
                    primary_key
                }),
                "path: {path:?}"
            );
        }
        for path in [vec!["missing"], vec!["keyed", "name"]] {
            let path = path.into_iter().map(ToOwned::to_owned).collect::<Vec<_>>();
            assert_eq!(store.get_schema_info("test", &path, None).unwrap(), None);
        }
        assert!(matches!(
            store.get_schema_info("missing", &[], None),
            Err(SchemaPathError::InvalidSchemaName(_))
        ));
        assert!(matches!(
            store.get_schema_info("test", &["name".into(), "invalid".into()], None),
            Err(SchemaPathError::InvalidTraversal)
        ));
    }

    #[test]
    fn schema_info_supports_avd_design_static_paths_without_dynamic_defaults() {
        let store = avd_design_navigation_store();
        assert_eq!(
            store
                .get_schema_info("avd_design", &["node_type_keys".into()], None)
                .unwrap(),
            Some(SchemaInfo {
                schema_type: "list",
                primary_key: Some("key")
            })
        );

        for dynamic_key in ["l3leaf", "servers", "tenants"] {
            assert_eq!(
                store
                    .get_schema_info("avd_design", &[dynamic_key.into()], None)
                    .unwrap(),
                None
            );
        }
    }

    #[test]
    fn schema_info_preserves_defaults_outside_original_blank_overrides() {
        let store = Store::from_json(
            &json!({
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
                .get_schema_info("avd_design", &["custom_nodes".into()], None)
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
                .get_schema_from_path("test", &["dynamic_name".into()], &data, None)
                .unwrap(),
            Some(SchemaView::Bool(_))
        ));
        assert!(matches!(
            store
                .get_schema_from_path("test", &["name".into()], &data, None)
                .unwrap(),
            Some(SchemaView::Str(_))
        ));
        let overrides =
            DynamicKeyOverrides::from_iter([("forced".into(), DynamicKeySource::NodeTypes)]);
        assert!(matches!(
            store
                .get_schema_from_path("test", &["forced".into()], &data, Some(&overrides))
                .unwrap(),
            Some(SchemaView::Bool(_))
        ));
    }

    #[test]
    fn path_navigation_reports_invalid_roots_and_traversal() {
        let store = Store::from_json(
            r#"{
                "test": {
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
            store.get_schema_from_path("missing", &[], &mapping, None),
            Err(SchemaPathError::InvalidSchemaName(name)) if name == "missing"
        ));
        assert!(matches!(
            store.get_schema_from_path("test", &["scalar".into()], &json!([]), None),
            Err(SchemaPathError::ValueNotADict)
        ));
        assert!(matches!(
            store.get_schema_from_path(
                "test",
                &["nested".into(), "missing".into()],
                &mapping,
                None,
            ),
            Ok(None)
        ));
        assert!(matches!(
            store.get_schema_from_path("test", &["empty_list".into(), "0".into()], &mapping, None,),
            Ok(None)
        ));
        assert!(matches!(
            store.get_schema_from_path(
                "test",
                &["list".into(), "not_an_index".into()],
                &mapping,
                None,
            ),
            Ok(None)
        ));
        assert!(matches!(
            store.get_schema_from_path("test", &["scalar".into(), "child".into()], &mapping, None,),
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
                "test": {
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
        let Some(SchemaView::Dict(root)) = store.get("test") else {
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
}
