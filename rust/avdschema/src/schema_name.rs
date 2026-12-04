// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Supported schema identities and their historical names.

#![deny(missing_docs)]

use std::borrow::Borrow;
use std::fmt;
use std::hash::Hash;
use std::hash::Hasher;
use std::str::FromStr;

/// A supported AVD schema. Historical names resolve to the same identity.
#[derive(
    Clone,
    Copy,
    Debug,
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    rkyv::Archive,
    rkyv::Serialize,
    rkyv::Deserialize,
    serde::Deserialize,
)]
#[rkyv(derive(Clone, Copy, Debug, PartialEq, Eq))]
#[serde(try_from = "String")]
pub enum SchemaName {
    /// AVD Design inputs.
    AvdDesign,
    /// `CloudVision` deployment inputs.
    CvDeploy,
    /// EOS structured configuration.
    EosConfig,
    /// Protocol describing AVD Design facts.
    EosDesignsFactsProtocol,
}

impl SchemaName {
    /// Parse a supported schema name, including historical aliases.
    pub fn new(value: impl AsRef<str>) -> Result<Self, InvalidSchemaName> {
        let value = value.as_ref();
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

impl ArchivedSchemaName {
    /// Return the canonical schema name without allocating.
    pub const fn as_str(&self) -> &'static str {
        match self {
            Self::AvdDesign => "avd_design",
            Self::CvDeploy => "cv_deploy",
            Self::EosConfig => "eos_config",
            Self::EosDesignsFactsProtocol => "eos_designs_facts_protocol",
        }
    }
}

// Native and archived keys must match borrowed string lookups.
impl Hash for SchemaName {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.as_str().hash(state);
    }
}

impl Hash for ArchivedSchemaName {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.as_str().hash(state);
    }
}

impl Borrow<str> for SchemaName {
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

impl Borrow<str> for ArchivedSchemaName {
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

impl serde::Serialize for SchemaName {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.as_str())
    }
}

impl TryFrom<String> for SchemaName {
    type Error = InvalidSchemaName;
    fn try_from(value: String) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

impl TryFrom<&str> for SchemaName {
    type Error = InvalidSchemaName;
    fn try_from(value: &str) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

impl FromStr for SchemaName {
    type Err = InvalidSchemaName;
    fn from_str(value: &str) -> Result<Self, Self::Err> {
        Self::new(value)
    }
}

impl AsRef<str> for SchemaName {
    fn as_ref(&self) -> &str {
        self.as_str()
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
            let schema_name = SchemaName::new(name).unwrap();
            assert_eq!(schema_name, expected);
            let serialized = serde_json::to_string(&schema_name).unwrap();
            assert_eq!(serialized, format!("\"{}\"", expected.as_str()));
            assert_eq!(
                serde_json::from_str::<SchemaName>(&format!("\"{name}\"")).unwrap(),
                expected
            );
        }
        for name in ["unknown", "", "with.dot", "space name"] {
            assert_eq!(SchemaName::new(name).unwrap_err().value, name);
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
                error.contains(&format!("Duplicate source schema '{canonical}'")),
                "{error}"
            );
            #[cfg(feature = "yaml")]
            {
                let yaml = format!("{canonical}:\n  type: dict\n{historic}:\n  type: dict\n");
                let yaml_error = yaml_parser::serde::from_str::<StoreSource>(&yaml)
                    .unwrap_err()
                    .to_string();
                assert!(
                    yaml_error.contains(&format!("Duplicate source schema '{canonical}'")),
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
            assert_eq!(reference.schema_name(), canonical);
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

    #[test]
    fn string_entrypoints_report_invalid_root_names_before_lookup_or_io() {
        let source = StoreSource::from_json("{}").unwrap();
        assert!(matches!(
            crate::Store::compile_schema(&source, "invalid.name"),
            Err(crate::StoreError::Compile(crate::CompileError::InvalidSchemaName(error)))
                if error.value == "invalid.name"
        ));
        #[cfg(feature = "dump_load_files")]
        {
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
}
