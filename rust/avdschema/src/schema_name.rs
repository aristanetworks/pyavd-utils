// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Supported schema identities and their historical names.

#![deny(missing_docs)]

use std::fmt;
use std::str::FromStr;

/// A supported AVD schema. Historical names resolve to the same identity.
#[cfg_attr(
    feature = "python",
    allow(
        clippy::unsafe_derive_deserialize,
        reason = "PyO3 generates unsafe methods; schema names deserialize through FromStr"
    )
)]
#[derive(
    Clone,
    Copy,
    Debug,
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    Hash,
    rkyv::Portable,
    rkyv::bytecheck::CheckBytes,
    rkyv::Archive,
    rkyv::Serialize,
    rkyv::Deserialize,
    serde_with::DeserializeFromStr,
)]
#[rkyv(as = Self)]
#[bytecheck(crate = rkyv::bytecheck)]
#[repr(u8)]
#[cfg_attr(
    feature = "python",
    pyo3::pyclass(frozen, eq, hash, from_py_object, module = "pyavd_utils.schema_store")
)]
pub enum SchemaName {
    /// AVD Design inputs.
    AvdDesign = 0,
    /// `CloudVision` deployment inputs.
    CvDeploy = 1,
    /// EOS structured configuration.
    EosConfig = 2,
    /// Protocol describing AVD Design facts.
    EosDesignsFactsProtocol = 3,
}

impl SchemaName {
    /// Return the canonical schema name.
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::AvdDesign => "avd_design",
            Self::CvDeploy => "cv_deploy",
            Self::EosConfig => "eos_config",
            Self::EosDesignsFactsProtocol => "eos_designs_facts_protocol",
        }
    }
}

impl serde::Serialize for SchemaName {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.as_str())
    }
}

impl FromStr for SchemaName {
    type Err = InvalidSchemaName;

    fn from_str(value: &str) -> Result<Self, Self::Err> {
        match value {
            "avd_design" | "eos_designs" => Ok(Self::AvdDesign),
            "cv_deploy" => Ok(Self::CvDeploy),
            "eos_config" | "eos_cli_config_gen" => Ok(Self::EosConfig),
            "eos_designs_facts_protocol" => Ok(Self::EosDesignsFactsProtocol),
            _ => Err(InvalidSchemaName {
                value: value.to_owned(),
            }),
        }
    }
}

impl fmt::Display for SchemaName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

/// A name outside the supported AVD schema set.
#[derive(Clone, Debug, PartialEq, Eq, derive_more::Display)]
#[display(
    "Invalid schema name '{value}': expected avd_design, eos_config, cv_deploy, eos_designs_facts_protocol (historical aliases eos_designs and eos_cli_config_gen are accepted)"
)]
pub struct InvalidSchemaName {
    /// Original name supplied by the caller or source document.
    pub value: String,
}

impl std::error::Error for InvalidSchemaName {}

#[cfg(test)]
mod tests {
    use super::SchemaName;
    use crate::Load as _;
    use crate::StoreSource;

    #[test]
    fn schema_names_are_canonical_and_accept_historical_aliases() {
        for (name, expected) in [
            ("avd_design", SchemaName::AvdDesign),
            ("eos_designs", SchemaName::AvdDesign),
            ("eos_config", SchemaName::EosConfig),
            ("eos_cli_config_gen", SchemaName::EosConfig),
            ("cv_deploy", SchemaName::CvDeploy),
            (
                "eos_designs_facts_protocol",
                SchemaName::EosDesignsFactsProtocol,
            ),
        ] {
            let schema_name = name.parse::<SchemaName>().unwrap();
            assert_eq!(schema_name, expected);
            let archived = rkyv::to_bytes::<rkyv::rancor::Error>(&schema_name).unwrap();
            assert_eq!(
                rkyv::access::<SchemaName, rkyv::rancor::Error>(&archived).unwrap(),
                &expected,
            );
            let serialized = serde_json::to_string(&schema_name).unwrap();
            assert_eq!(serialized, format!("\"{}\"", expected.as_str()));
            assert_eq!(
                serde_json::from_str::<SchemaName>(&format!("\"{name}\"")).unwrap(),
                expected
            );
        }
        assert!(rkyv::access::<SchemaName, rkyv::rancor::Error>(&[u8::MAX]).is_err());
        for name in ["unknown", "", "with.dot", "space name"] {
            assert_eq!(name.parse::<SchemaName>().unwrap_err().value, name);
            let source_json = serde_json::json!({name: {"type": "dict"}}).to_string();
            assert!(
                StoreSource::from_json(&source_json)
                    .unwrap_err()
                    .to_string()
                    .contains("Invalid schema name")
            );
        }
    }

    #[test]
    fn source_stores_reject_duplicate_schema_identities() {
        for (canonical, historic) in [
            ("avd_design", "eos_designs"),
            ("eos_config", "eos_cli_config_gen"),
        ] {
            let source =
                serde_json::json!({canonical: {"type": "dict"}, historic: {"type": "dict"}})
                    .to_string();
            let error = StoreSource::from_json(&source).unwrap_err().to_string();
            assert!(
                error.contains(&format!("Duplicate source schema '{canonical}': check for duplicate names or historical aliases")),
                "{error}"
            );
            #[cfg(feature = "yaml")]
            {
                let yaml = format!("{canonical}:\n  type: dict\n{historic}:\n  type: dict\n");
                let yaml_error = yaml_parser::serde::from_str::<StoreSource>(&yaml)
                    .unwrap_err()
                    .to_string();
                assert!(
                    yaml_error.contains(&format!("Duplicate source schema '{canonical}': check for duplicate names or historical aliases")),
                    "{yaml_error}"
                );
            }
            #[cfg(feature = "dump_load_files")]
            {
                let paths = [canonical, historic]
                    .map(|name| {
                        (
                            name.to_owned(),
                            std::path::PathBuf::from("nonexistent-schema.json"),
                        )
                    })
                    .into_iter()
                    .collect();
                assert!(matches!(StoreSource::new_from_paths(paths),
                    Err(crate::LoadError::DuplicateSchemaName { schema_name })
                        if schema_name.as_str() == canonical));
            }
        }
        let error =
            StoreSource::from_json(r#"{"cv_deploy":{"type":"dict"},"cv_deploy":{"type":"dict"}}"#)
                .unwrap_err()
                .to_string();
        assert!(error.contains("Duplicate source schema 'cv_deploy'"));
    }

    #[test]
    fn historical_references_serialize_with_canonical_schema_names() {
        for (historic, canonical) in [
            ("eos_designs", "avd_design"),
            ("eos_cli_config_gen", "eos_config"),
        ] {
            let reference: crate::SchemaPath =
                serde_json::from_str(&format!("\"{historic}#/keys/value\"")).unwrap();
            assert_eq!(reference.schema_name(), canonical.parse().unwrap());
            assert_eq!(
                serde_json::to_string(&reference).unwrap(),
                format!("\"{canonical}#/keys/value\"")
            );
        }
    }

    #[test]
    fn reference_loading_rejects_unsupported_schema_names() {
        for name in ["unknown", "avd_meta_schema"] {
            let error = serde_json::from_str::<crate::SchemaPath>(&format!("\"{name}#\""))
                .unwrap_err()
                .to_string();
            assert!(
                error.contains(&format!("Invalid schema name '{name}'")),
                "{error}"
            );
        }
    }

    #[cfg(feature = "dump_load_files")]
    #[test]
    fn path_inputs_report_invalid_root_names_before_io() {
        for name in ["invalid.name", "avd_meta_schema"] {
            let paths = std::collections::HashMap::from([(
                name.to_owned(),
                std::path::PathBuf::from("nonexistent-schema.json"),
            )]);
            assert!(matches!(
                StoreSource::new_from_paths(paths),
                Err(crate::LoadError::InvalidSchemaName(error)) if error.value == name
            ));
        }
    }
}
