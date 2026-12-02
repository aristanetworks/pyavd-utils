// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Data-path traversal and dynamic- and prefix-key resolution over compiled schema views.
//!
//! Static keys and list items can be followed without input data. Dynamic dictionary keys are
//! different: their concrete names come from values elsewhere in the input document, schema
//! defaults, and optional caller overrides, so they are resolved for each operation rather than
//! archived in [`Store`].
//!
//! Custom structured configuration keys use prefixes from the `avd_design` input or its
//! schema default to select keys in `eos_config`. The schema reference is compiled into the
//! store; concrete dynamic and custom key names are resolved from each operation's data.

use std::borrow::Cow;

use ordermap::OrderMap;
use schema_data::SchemaDataMapping;
use schema_data::SchemaDataSequence as _;
use schema_data::SchemaDataValue;

use crate::AvdDesignRootView;
use crate::DeprecationView;
use crate::DictView;
use crate::DynamicKeyOverrides;
use crate::SchemaValueView;
use crate::SchemaView;
use crate::Store;
use crate::store::CUSTOM_STRUCTURED_CONFIGURATION_PREFIX;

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
    /// Path resolution is performed without caller-provided data or dynamic-key overrides.
    /// For `avd_design`, empty `node_type_keys`, `connected_endpoints_keys`, and
    /// `network_services_keys` lists suppress the corresponding dynamic-key defaults.
    /// Custom structured configuration keys use their schema-default prefixes.
    /// Numeric path components traverse list items.
    pub fn get_schema_info(
        &self,
        schema_name: &str,
        data_path: &[String],
    ) -> Result<Option<SchemaInfo<'_>>, SchemaPathError> {
        let schema_name = crate::schema_name::canonical_schema_name(schema_name);
        let empty_data = if schema_name == "avd_design" {
            serde_json::json!({
                "node_type_keys": [],
                "connected_endpoints_keys": [],
                "network_services_keys": [],
            })
        } else {
            serde_json::Value::Object(serde_json::Map::new())
        };
        let Some(view) = self.get_schema_from_path(schema_name, data_path, &empty_data, None)?
        else {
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

    /// Return the effective schema covering a data path.
    ///
    /// Dynamic and prefix keys are resolved at the root dictionary from the supplied
    /// data and optional dynamic-key overrides. Nested dynamic and prefix keys are not
    /// supported. Static keys use direct lookup; numeric path components select list items.
    ///
    /// An empty path selects the root, and absent child schemas return `None`. Unknown
    /// roots, non-dictionary input for a dictionary root, and traversal through scalars
    /// return a path error.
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
        let input = data_value
            .as_mapping()
            .ok_or(SchemaPathError::ValueNotADict)?;
        let root_child = match view {
            SchemaView::Dict(schema) => schema.key(root_key),
            SchemaView::AvdDesignRoot(schema) => schema
                .dict()
                .key(root_key)
                .or_else(|| schema.resolve_non_static_key(input, root_key, dynamic_key_overrides)),
            _ => return Err(SchemaPathError::SchemaNotDict),
        };
        let Some(root_child) = root_child else {
            return Ok(None);
        };
        view = root_child;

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
}

/// Resolve the concrete keys covered by the AVD Design root's dynamic keys.
///
/// Input values take precedence over schema defaults. Defaults are used only when the
/// source root is absent; present sources with no usable values suppress them. Caller
/// overrides are applied last. Removed dynamic-key schemas are excluded.
pub fn resolve_dynamic_keys<'store, 'input, M>(
    schema: AvdDesignRootView<'store>,
    input: M,
    overrides: Option<&DynamicKeyOverrides>,
) -> OrderMap<String, SchemaView<'store>>
where
    M: SchemaDataMapping<'input>,
{
    collect_dynamic_keys(schema, input, overrides, |schema| schema)
}

/// Collect dynamic names from input or defaults, applying caller overrides last.
/// Removed schemas are excluded; later entries replace earlier entries for the same name.
fn collect_dynamic_keys<'store, 'input, M, T>(
    schema: AvdDesignRootView<'store>,
    input: M,
    overrides: Option<&DynamicKeyOverrides>,
    resolution: impl Fn(SchemaView<'store>) -> T,
) -> OrderMap<String, T>
where
    M: SchemaDataMapping<'input>,
{
    let mut resolved = OrderMap::new();
    for (path, dynamic_schema) in schema.dynamic_keys() {
        if dynamic_schema
            .deprecation()
            .is_some_and(DeprecationView::removed)
        {
            continue;
        }
        let values = dynamic_values_at_path(path, input).or_else(|| {
            schema
                .default_dynamic_keys(path)
                .map(|values| values.map(ToOwned::to_owned).collect())
        });
        for key in values.into_iter().flatten() {
            resolved.insert(key, resolution(dynamic_schema));
        }
    }
    if let Some(overrides) = overrides {
        for (concrete_key, path) in overrides {
            let Some(dynamic_schema) = schema.dynamic_key(path) else {
                continue;
            };
            if dynamic_schema
                .deprecation()
                .is_some_and(DeprecationView::removed)
            {
                continue;
            }
            resolved.insert(concrete_key.clone(), resolution(dynamic_schema));
        }
    }
    resolved
}

/// Effective handling of a concrete dictionary key.
#[derive(Clone, Copy, Debug)]
pub enum KeyResolution<'store> {
    /// Validate the value against the selected schema.
    Schema(SchemaView<'store>),
    /// Validate custom structured configuration with relaxed validation.
    CustomSchema {
        /// Effective schema for the value.
        schema: SchemaView<'store>,
        /// Byte length of the matched prefix in the original input key.
        /// Used to borrow that prefix when formatting deprecation replacement suggestions.
        prefix_length: usize,
    },
    /// Reject the key, for example when a target dictionary rejects a prefix suffix.
    Invalid,
    /// Accept the value without validation, for example for a permitted undeclared suffix.
    Allowed,
}

/// Dictionary keys normalized from dynamic declarations and custom structured configuration.
/// Static keys retain precedence without copying the dictionary's static key table.
#[derive(Debug)]
pub struct ResolvedKeys<'store> {
    schema: DictView<'store>,
    keys: OrderMap<String, KeyResolution<'store>>,
}

impl<'store> ResolvedKeys<'store> {
    /// Look up a concrete key using static, dynamic, then prefix precedence.
    ///
    /// `None` means the key has no declared handling; an explicit `Allowed` or `Invalid`
    /// result instead reflects the custom target's policy for an undeclared suffix.
    #[inline]
    pub fn get(&self, key: &str) -> Option<KeyResolution<'store>> {
        self.schema
            .key(key)
            .map(KeyResolution::Schema)
            .or_else(|| self.keys.get(key).copied())
    }
}

impl<'store> AvdDesignRootView<'store> {
    /// Resolve a dynamic or custom structured configuration key.
    ///
    /// Return `None` for keys without a schema, including permitted undeclared suffixes.
    #[inline(never)]
    fn resolve_non_static_key<'input, M>(
        self,
        input: M,
        key: &str,
        overrides: Option<&DynamicKeyOverrides>,
    ) -> Option<SchemaView<'store>>
    where
        M: SchemaDataMapping<'input>,
    {
        let resolved = self.resolve_keys(input, overrides, [key]);
        match resolved.get(key) {
            Some(KeyResolution::Schema(schema) | KeyResolution::CustomSchema { schema, .. }) => {
                Some(schema)
            }
            _ => None,
        }
    }

    /// Resolve dynamic and custom structured configuration keys for the AVD Design root.
    ///
    /// Static keys and exact dynamic names take precedence over prefix matches.
    /// Input prefixes override schema defaults.
    /// `keys` supplies the input keys, or a requested key for schema navigation.
    pub fn resolve_keys<'input, M>(
        self,
        input: M,
        overrides: Option<&DynamicKeyOverrides>,
        keys: impl IntoIterator<Item = impl AsRef<str>>,
    ) -> ResolvedKeys<'store>
    where
        M: SchemaDataMapping<'input>,
    {
        let mut resolved = collect_dynamic_keys(self, input, overrides, KeyResolution::Schema);
        let target = self.structured_config_schema();
        let mut prefixes = None;
        for key in keys {
            let key = key.as_ref();
            if key != CUSTOM_STRUCTURED_CONFIGURATION_PREFIX
                && self.dict().key(key).is_none()
                && !resolved.contains_key(key)
            {
                let prefixes = prefixes.get_or_insert_with(|| {
                    custom_structured_configuration_prefixes(self.dict(), input)
                });
                if let Some(resolution) =
                    resolve_custom_structured_configuration_key(target, prefixes, key)
                {
                    resolved.insert(key.to_owned(), resolution);
                }
            }
        }
        ResolvedKeys {
            schema: self.dict(),
            keys: resolved,
        }
    }
}

/// Read custom prefixes from the input field, falling back to its schema default only if absent.
///
/// String items are borrowed; supported scalar items are coerced to strings. Other items
/// are ignored. An empty list or a non-list input yields no prefixes and suppresses
/// the default.
fn custom_structured_configuration_prefixes<'prefix, 'store: 'prefix, 'input: 'prefix, M>(
    schema: DictView<'store>,
    input: M,
) -> Vec<Cow<'prefix, str>>
where
    M: SchemaDataMapping<'input>,
{
    if let Some(value) = input.get(CUSTOM_STRUCTURED_CONFIGURATION_PREFIX) {
        return value
            .as_sequence()
            .into_iter()
            .flat_map(|items| items.iter())
            .filter_map(SchemaDataValue::as_string)
            .collect();
    }
    match schema
        .key(CUSTOM_STRUCTURED_CONFIGURATION_PREFIX)
        .and_then(SchemaView::default)
    {
        Some(SchemaValueView::List(values)) => values
            .iter()
            .filter_map(|value| match value {
                SchemaValueView::String(value) => Some(Cow::Borrowed(value)),
                SchemaValueView::I64(value) => Some(Cow::Owned(value.to_string())),
                SchemaValueView::U64(value) => Some(Cow::Owned(value.to_string())),
                SchemaValueView::Bool(value) => {
                    Some(Cow::Borrowed(if value { "True" } else { "False" }))
                }
                _ => None,
            })
            .collect(),
        _ => Vec::new(),
    }
}

/// Select the target schema for a concrete key by stripping configured prefixes in order.
///
/// Continue past overlapping matches until a declared suffix is found. If prefixes match
/// but no suffix is declared, use the target's unknown-key policy; return `None` when no
/// prefix matches. Retain the matched byte length for replacement-message formatting.
fn resolve_custom_structured_configuration_key<'store>(
    target: DictView<'store>,
    prefixes: &[Cow<'_, str>],
    key: &str,
) -> Option<KeyResolution<'store>> {
    let mut matched = false;
    for prefix in prefixes {
        if let Some(suffix) = key.strip_prefix(prefix.as_ref()) {
            matched = true;
            if let Some(schema) = target.key(suffix) {
                return Some(KeyResolution::CustomSchema {
                    schema,
                    prefix_length: prefix.len(),
                });
            }
        }
    }
    matched.then(|| {
        if target.allow_other_keys() {
            KeyResolution::Allowed
        } else {
            KeyResolution::Invalid
        }
    })
}

/// Read coercible dynamic names at a dotted path, preserving input order and duplicates.
///
/// Return `None` only when the source root is absent, allowing schema-default fallback.
/// A present root with no reachable coercible values returns `Some` with no names, so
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

/// Append scalar names from a path, branching over lists of dictionaries as needed.
///
/// At each leaf, use the shared scalar/list coercion rules. Traverse values directly
/// because name discovery does not need to allocate the corresponding data paths.
fn collect_dynamic_values<'input, 'path, V: SchemaDataValue<'input>>(
    value: V,
    mut path: impl Iterator<Item = &'path str> + Clone,
    values: &mut Vec<String>,
) {
    let Some(component) = path.next() else {
        values.extend(schema_data::string_values(value));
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
                store.get_schema_info("test", &path).unwrap(),
                Some(SchemaInfo {
                    schema_type,
                    primary_key
                }),
                "path: {path:?}"
            );
        }
        for path in [vec!["missing"], vec!["keyed", "name"]] {
            let path = path.into_iter().map(ToOwned::to_owned).collect::<Vec<_>>();
            assert_eq!(store.get_schema_info("test", &path).unwrap(), None);
        }
        assert!(matches!(
            store.get_schema_info("missing", &[]),
            Err(SchemaPathError::InvalidSchemaName(_))
        ));
        assert!(matches!(
            store.get_schema_info("test", &["name".into(), "invalid".into()]),
            Err(SchemaPathError::InvalidTraversal)
        ));
    }

    #[test]
    fn schema_info_supports_avd_design_static_paths_without_dynamic_defaults() {
        let store = avd_design_navigation_store();
        for schema_name in ["avd_design", "eos_designs"] {
            assert_eq!(
                store
                    .get_schema_info(schema_name, &["node_type_keys".into()])
                    .unwrap(),
                Some(SchemaInfo {
                    schema_type: "list",
                    primary_key: Some("key")
                })
            );

            for dynamic_key in ["l3leaf", "servers", "tenants"] {
                assert_eq!(
                    store
                        .get_schema_info(schema_name, &[dynamic_key.into()])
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
                .get_schema_info("avd_design", &["custom_nodes".into()])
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
                .get_schema_from_path("avd_design", &["dynamic_name".into()], &data, None)
                .unwrap(),
            Some(SchemaView::Bool(_))
        ));
        assert!(matches!(
            store
                .get_schema_from_path("avd_design", &["name".into()], &data, None)
                .unwrap(),
            Some(SchemaView::Str(_))
        ));
        let overrides = DynamicKeyOverrides::from_iter([(
            "forced".into(),
            "network_services_keys.name".into(),
        )]);
        assert!(matches!(
            store
                .get_schema_from_path("avd_design", &["forced".into()], &data, Some(&overrides))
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
    fn dynamic_key_resolution_excludes_removed_and_invalid_overrides() {
        let store = Store::from_json(
            r#"{
                "eos_config": {"type": "dict"},
                "avd_design": {
                    "type": "dict",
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
        let Some(SchemaView::AvdDesignRoot(root)) = store.get("avd_design") else {
            panic!("test root should be a dict")
        };
        let input = json!({
            "node_type_keys": [{"key": "live"}],
            "custom_node_type_keys": [{"key": "gone"}]
        });
        let overrides = DynamicKeyOverrides::from_iter([
            ("forced".into(), "node_type_keys.key".into()),
            ("forced_removed".into(), "custom_node_type_keys.key".into()),
            ("unknown".into(), "missing".into()),
        ]);

        let resolved = resolve_dynamic_keys(
            root,
            input.as_object().expect("input should be a mapping"),
            Some(&overrides),
        );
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
        ], "empty": [], "invalid": false}});
        let input = input.as_object().unwrap();
        assert_eq!(
            dynamic_values_at_path("source.groups.names", input).unwrap(),
            ["first", "123", "True", "last", "first", "False", "1.5"]
        );
        for path in [
            "source.empty.names",
            "source.invalid.names",
            "source.missing",
        ] {
            assert_eq!(dynamic_values_at_path(path, input), Some(Vec::new()));
        }
        assert_eq!(dynamic_values_at_path("missing.names", input), None);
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
            "other": {"type": "dict", "$ref": "avd_design#"},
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
                .get_schema_from_path("avd_design", &[key.into()], &input, None)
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
                .get_schema_info("avd_design", &["123other".into()])
                .unwrap(),
            Some(SchemaInfo {
                schema_type: "int",
                primary_key: None
            })
        );
        let overrides = DynamicKeyOverrides::from_iter([(
            "custom_other".into(),
            "network_services_keys.name".into(),
        )]);
        assert!(matches!(
            store
                .get_schema_from_path(
                    "avd_design",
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
                    .get_schema_from_path("avd_design", &["custom_other".into()], &input, None)
                    .unwrap()
                    .is_none()
            );
        }
        for (root, key) in [
            ("other", "custom_other"),
            ("eos_config", "custom_other"),
            ("avd_design", "custom_unknown"),
            ("avd_design", "custom_"),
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
            "other": {"type": "dict", "$ref": "avd_design#"},
            "eos_config": {"type": "dict", "keys": {"number": {"type": "int"}}}
        }"#).unwrap();
        assert_eq!(
            store.archived().roots.get("avd_design"),
            store.archived().roots.get("other")
        );
        for (root, matches) in [
            ("avd_design", true),
            ("other", false),
            ("eos_designs", true),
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
    #[test]
    fn interned_root_views_keep_dynamic_key_scope() {
        let store = Store::from_json(r#"{
            "eos_config": {"type": "dict"},
            "avd_design": {"type": "dict", "keys": {
                "node_type_keys": {"type": "list", "items": {"type": "dict", "keys": {"key": {"type": "str"}}}}
            }, "dynamic_keys": {"node_type_keys.key": {"type": "bool"}}},
            "other": {"type": "dict", "$ref": "avd_design#"}
        }"#).unwrap();
        assert_eq!(
            store.archived().roots.get("avd_design"),
            store.archived().roots.get("other")
        );
        for (root, resolves_dynamic) in [
            ("avd_design", true),
            ("eos_designs", true),
            ("other", false),
        ] {
            let schema = store
                .get_schema_from_path(
                    root,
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
