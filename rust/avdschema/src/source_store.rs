// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.
use std::collections::HashMap;
#[cfg(feature = "dump_load_files")]
use std::path::PathBuf;

use serde::Deserialize;
use serde::Serialize;

use crate::dict::SourceRootDict;
use crate::dict::root::SourceRootSchema;
use crate::utils::dump::Dump;
use crate::utils::load::Load;
#[cfg(feature = "dump_load_files")]
use crate::utils::load::LoadError;
#[cfg(feature = "dump_load_files")]
use crate::utils::load::LoadFromFragments as _;

/// Source store containing named AVD schema roots.
/// The authoring metaschema is skipped when present as a top-level store entry.
///
/// Every named schema is a [`SourceRootDict`]. Recursive values below a root use
/// [`crate::any::SourceSchema`] and therefore cannot declare document metadata, reusable
/// definitions, or dynamic keys.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct StoreSource {
    #[serde(flatten)]
    schemas: HashMap<crate::SchemaName, SourceRootSchema>,
}

impl StoreSource {
    /// Load one JSON schema document as a named dictionary root.
    ///
    /// Unlike [`Load::from_json`], the input is a schema document rather than a mapping of
    /// schema names to documents. Deserialization accepts root-only properties and preserves
    /// the input line and column in errors. The supplied name is used for reference resolution.
    pub fn from_schema_json(
        schema_name: &str,
        schema_json: &str,
    ) -> Result<Self, serde_json::Error> {
        let schema = serde_json::from_str::<SourceRootSchema>(schema_json)?;
        Ok(Self {
            schemas: HashMap::from([(
                crate::SchemaName::new(schema_name).map_err(serde::de::Error::custom)?,
                schema,
            )]),
        })
    }

    /// Return the schema names present in this store.
    pub fn schema_names(&self) -> Vec<&crate::SchemaName> {
        let mut schema_names: Vec<_> = self.schemas.keys().collect();
        schema_names.sort_unstable();
        schema_names
    }

    pub fn get(&self, schema_name: &str) -> Result<&SourceRootDict, SchemaStoreError> {
        let name = crate::SchemaName::new(schema_name)
            .map_err(|_error| SchemaStoreError::InvalidSchemaName(schema_name.to_owned()))?;
        self.schemas
            .get(&name)
            .map(SourceRootSchema::as_dict)
            .ok_or_else(|| SchemaStoreError::InvalidSchemaName(schema_name.to_owned()))
    }

    /// Create a new store instance based on the schema files in the given paths.
    /// If a path points to a directory, files matching `*.yml` are read in filename order and
    /// inherited into one root schema.
    /// If a path points to a single .yml or .json file it will be used directly.
    /// If a path points to a .gz file it will decompressed and the inner file,
    /// which must be a json file, will then be used.
    #[cfg(feature = "dump_load_files")]
    pub fn new_from_paths(schema_paths: HashMap<String, PathBuf>) -> Result<Self, LoadError> {
        let mut normalized_paths = HashMap::new();
        for (schema_name, schema_path) in schema_paths {
            let schema_name = crate::SchemaName::new(schema_name)?;
            if normalized_paths.insert(schema_name, schema_path).is_some() {
                return Err(LoadError::DuplicateSchemaName { schema_name });
            }
        }
        let mut schemas = HashMap::new();
        for (schema_name, schema_path) in normalized_paths {
            let schema = if schema_path.is_dir() {
                SourceRootSchema::from_fragments(&schema_path)?
            } else {
                SourceRootSchema::from_file(Some(&schema_path))?
            };
            schemas.insert(schema_name, schema);
        }
        Ok(StoreSource { schemas })
    }
}
impl<'de> Deserialize<'de> for StoreSource {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct StoreVisitor;
        impl<'de> serde::de::Visitor<'de> for StoreVisitor {
            type Value = StoreSource;
            fn expecting(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                formatter.write_str("a store of named AVD schemas")
            }
            fn visit_map<M: serde::de::MapAccess<'de>>(
                self,
                mut map: M,
            ) -> Result<Self::Value, M::Error> {
                let mut schemas = HashMap::new();
                while let Some(name) = map.next_key::<String>()? {
                    if name == "avd_meta_schema" {
                        map.next_value::<serde::de::IgnoredAny>()?;
                        continue;
                    }
                    let name = crate::SchemaName::new(name).map_err(serde::de::Error::custom)?;
                    let schema = map.next_value::<SourceRootSchema>()?;
                    if schemas.insert(name, schema).is_some() {
                        return Err(serde::de::Error::custom(format_args!(
                            "Duplicate source schema '{name}'"
                        )));
                    }
                }
                Ok(StoreSource { schemas })
            }
        }
        deserializer.deserialize_map(StoreVisitor)
    }
}

impl Dump for StoreSource {}
impl Load for StoreSource {}

#[derive(Debug, derive_more::Display, derive_more::From)]
pub enum SchemaStoreError {
    #[display("Schema name '{_0}' not found in the schema store.")]
    InvalidSchemaName(String),
}

#[cfg(test)]
mod tests {
    use super::Load as _;
    #[cfg(feature = "dump_load_files")]
    use crate::Dump as _;
    use crate::StoreSource;
    #[cfg(feature = "dump_load_files")]
    use crate::utils::test_utils::get_avd_store;
    use crate::utils::test_utils::get_test_store;
    #[cfg(feature = "dump_load_files")]
    use crate::utils::test_utils::get_tmp_file;

    #[test]
    #[cfg(feature = "dump_load_files")]
    fn dump_avd_store() {
        // Dumping uncompressed and compressed schema.
        let store = get_avd_store();

        let json_file_path = get_tmp_file("test_dump_avd_store_resolved.json");
        let json_result = store.to_file(Some(&json_file_path));
        assert!(json_result.is_ok(), "{json_file_path:?}: {json_result:?}");

        // Now dump as compressed file to see the size difference
        let gzip_file_path = get_tmp_file("test_dump_avd_store_resolved.gz");
        let gzip_result = store.to_file(Some(&gzip_file_path));
        assert!(gzip_result.is_ok(), "{gzip_file_path:?}: {gzip_result:?}");

        #[cfg(feature = "xz2")]
        {
            let xz_file_path = get_tmp_file("test_dump_avd_store_resolved.xz2");
            let xz_result = store.to_file(Some(&xz_file_path));
            assert!(xz_result.is_ok(), "{xz_file_path:?}: {xz_result:?}");
        }
    }

    #[test]
    #[cfg(feature = "dump_load_files")]
    fn load_avd_store() {
        let store = get_avd_store();

        // Write this test's input files, then load and compare them.
        let json_file_path = get_tmp_file("test_load_avd_store_resolved.json");
        let json_write_result = store.to_file(Some(&json_file_path));
        assert!(
            json_write_result.is_ok(),
            "{json_file_path:?}: {json_write_result:?}"
        );
        let json_result = StoreSource::from_file(Some(&json_file_path));
        assert!(json_result.is_ok(), "{json_file_path:?}: {json_result:?}");
        assert_eq!(json_result.unwrap(), *store);

        let gzip_file_path = get_tmp_file("test_load_avd_store_resolved.gz");
        let gzip_write_result = store.to_file(Some(&gzip_file_path));
        assert!(
            gzip_write_result.is_ok(),
            "{gzip_file_path:?}: {gzip_write_result:?}"
        );
        let gzip_result = StoreSource::from_file(Some(&gzip_file_path));
        assert!(gzip_result.is_ok(), "{gzip_file_path:?}: {gzip_result:?}");
        assert_eq!(gzip_result.unwrap(), *store);

        #[cfg(feature = "xz2")]
        {
            let xz_file_path = get_tmp_file("test_load_avd_store_resolved.xz2");
            let xz_write_result = store.to_file(Some(&xz_file_path));
            assert!(
                xz_write_result.is_ok(),
                "{xz_file_path:?}: {xz_write_result:?}"
            );
            let xz_result = StoreSource::from_file(Some(&xz_file_path));
            assert!(xz_result.is_ok(), "{xz_file_path:?}: {xz_result:?}");
            assert_eq!(xz_result.unwrap(), *store);
        }
    }

    #[test]
    #[cfg(feature = "dump_load_files")]
    #[ignore = "Test only used for manual performance testing"]
    fn quick_load_avd_store_json() {
        //Depends on dump to be done before. This is just here to test the speed of loading from the file.
        let file_path = get_tmp_file("test_dump_avd_store_resolved.json");
        let result = StoreSource::from_file(Some(&file_path));
        assert!(result.is_ok());
    }

    #[test]
    #[cfg(feature = "dump_load_files")]
    #[ignore = "Test only used for manual performance testing"]
    fn quick_load_avd_store_gz() {
        //Depends on dump to be done before. This is just here to test the speed of loading from the file.
        let file_path = get_tmp_file("test_dump_avd_store_resolved.gz");
        let result = StoreSource::from_file(Some(&file_path));
        assert!(result.is_ok());
    }

    #[test]
    #[cfg(feature = "dump_load_files")]
    #[ignore = "Test only used for manual performance testing"]
    fn quick_load_avd_store_xz2() {
        //Depends on dump to be done before. This is just here to test the speed of loading from the file.
        let file_path = get_tmp_file("test_dump_avd_store_resolved.xz2");
        let result = StoreSource::from_file(Some(&file_path));
        assert!(result.is_ok());
    }

    #[test]
    fn schema_names_returns_sorted_store_keys() {
        let store = get_test_store();

        assert_eq!(
            store
                .schema_names()
                .iter()
                .map(|name| name.as_str())
                .collect::<Vec<_>>(),
            ["avd_design", "cv_deploy", "eos_config"]
        );
    }

    #[test]
    fn source_store_ignores_top_level_metaschema() {
        let json = r#"{
            "avd_meta_schema": {"type": "object", "properties": {"type": {"type": "string"}}},
            "cv_deploy": {"type": "dict", "keys": {"value": {"type": "str"}}}
        }"#;
        let source = StoreSource::from_json(json).unwrap();
        assert_eq!(source.schema_names(), vec![&crate::SchemaName::CvDeploy]);
        let serialized = serde_json::to_value(&source).unwrap();
        assert!(serialized.get("avd_meta_schema").is_none());
        assert!(
            crate::Store::compile(&source)
                .unwrap()
                .get("cv_deploy")
                .is_some()
        );
        #[cfg(feature = "yaml")]
        {
            let yaml = "avd_meta_schema:\n  type: object\ncv_deploy:\n  type: dict\n  keys:\n    value:\n      type: str\n";
            let from_yaml: StoreSource = yaml_parser::serde::from_str(yaml).unwrap();
            assert_eq!(from_yaml, source);
        }
    }

    #[test]
    fn source_store_requires_dictionary_roots() {
        for invalid_root in [r#"{"type":"str"}"#, r#"{"keys":{}}"#] {
            let json = format!(r#"{{"cv_deploy":{invalid_root}}}"#);
            assert!(StoreSource::from_json(&json).is_err());
        }
    }

    #[test]
    fn root_only_properties_are_rejected_on_nested_dictionaries() {
        for (property, value) in [
            (
                "dynamic_keys",
                serde_json::json!({"node_type_keys.key": {"type": "str"}}),
            ),
            ("$defs", serde_json::json!({"shared": {"type": "str"}})),
            ("$id", serde_json::json!("nested")),
            ("$schema", serde_json::json!("avd_meta_schema")),
        ] {
            let mut nested = serde_json::json!({"type": "dict"});
            nested
                .as_object_mut()
                .unwrap()
                .insert(property.to_owned(), value);
            let json = serde_json::json!({
                "cv_deploy": {"type": "dict", "keys": {"nested": nested}}
            })
            .to_string();
            assert!(
                StoreSource::from_json(&json).is_err(),
                "accepted {property}"
            );
        }
    }

    #[test]
    fn root_dictionary_accepts_root_metadata_and_dynamic_keys() {
        let store = StoreSource::from_json(
            r#"{
                "cv_deploy": {
                    "type": "dict",
                    "$id": "cv_deploy",
                    "$schema": "avd_meta_schema",
                    "dynamic_keys": {"node_type_keys.key": {"type": "str"}},
                    "$defs": {"shared": {"type": "int"}}
                }
            }"#,
        )
        .unwrap();
        let root = store.get("cv_deploy").unwrap();
        assert_eq!(root.schema_id.as_deref(), Some("cv_deploy"));
        assert_eq!(root.schema_schema.as_deref(), Some("avd_meta_schema"));
        assert_eq!(
            root.dynamic_keys.as_ref().map(ordermap::OrderMap::len),
            Some(1)
        );
        assert_eq!(
            root.schema_defs.as_ref().map(ordermap::OrderMap::len),
            Some(1)
        );
    }

    #[test]
    fn source_store_accepts_null_for_historical_optional_fields() {
        let store = StoreSource::from_json(
            r#"{
                "cv_deploy": {
                    "type": "dict",
                    "description": null,
                    "required": null,
                    "keys": {"value": {"type": "str", "default": null}}
                }
            }"#,
        )
        .unwrap();

        let root = store.get("cv_deploy").unwrap();
        assert!(root.base.description.is_none());
        assert!(root.base.required.is_none());
        assert!(matches!(
            root.keys.as_ref().and_then(|keys| keys.get("value")),
            Some(crate::any::SourceSchema::Str(value)) if value.base.default.is_none()
        ));
    }
}
