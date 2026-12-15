// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Ownership, loading, and integrity of the compiled schema store.

#![allow(
    clippy::mem_forget,
    reason = "self_cell internally uses mem::forget to safely construct its self-referential owner"
)]

#[cfg(any(feature = "dump_load_files", feature = "mmap"))]
use std::path::Path;
use std::sync::OnceLock;

use fancy_regex::Regex;
#[cfg(feature = "mmap")]
use mmap_guard::FileData;
use rkyv::rancor::Error as RkyvError;
use self_cell::self_cell;

use crate::AvdDesignRootView;
use crate::Load as _;
use crate::SchemaView;
use crate::StoreSource;
use crate::compiled::ARCHIVE_FORMAT_VERSION;
use crate::compiled::ARCHIVE_HEADER_LENGTH;
use crate::compiled::ARCHIVE_MAGIC;
use crate::compiled::ArchivedCompiledStore;
use crate::compiled::ArchivedSchemaId;
use crate::compiled::CompiledStore;

pub(crate) const CUSTOM_STRUCTURED_CONFIGURATION_PREFIX: &str =
    "custom_structured_configuration_prefix";

enum ArchiveBytes {
    #[cfg(feature = "mmap")]
    Mapped(FileData),
    Owned(rkyv::util::AlignedVec),
}

impl AsRef<[u8]> for ArchiveBytes {
    fn as_ref(&self) -> &[u8] {
        match self {
            #[cfg(feature = "mmap")]
            Self::Mapped(data) => data.as_ref(),
            Self::Owned(data) => data.as_slice(),
        }
    }
}

struct ArchiveRoot<'a>(&'a ArchivedCompiledStore);

self_cell!(
    struct ArchiveCell {
        owner: ArchiveBytes,

        #[covariant]
        dependent: ArchiveRoot,
    }
);

/// Immutable compiled schema store plus process-local derived caches.
///
/// A store either owns aligned archive bytes compiled in this process or retains a native
/// memory mapping. Views borrow directly from those bytes without deserializing schema nodes into
/// separate Rust objects. The custom structured configuration schema is bound during compilation.
/// The only mutable derived state is the thread-safe regular-expression cache.
pub struct Store {
    archive: ArchiveCell,
    compiled_patterns: Vec<OnceLock<Result<Regex, String>>>,
}

impl std::fmt::Debug for Store {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Store")
            .field("roots", &self.archived().roots.len())
            .field("compiled_patterns", &self.compiled_patterns.len())
            .finish_non_exhaustive()
    }
}

impl Store {
    /// Load a JSON schema source and compile it into process-owned archived bytes.
    pub fn from_json(json: &str) -> Result<Self, StoreError> {
        let source = StoreSource::from_json(json)
            .map_err(|error| StoreError::InvalidSource(error.to_string()))?;
        Self::compile(&source)
    }

    /// Load gzip-compressed JSON schema source and compile it into process-owned archived bytes.
    #[cfg(feature = "gzip")]
    pub fn from_gz_bytes(bytes: &[u8]) -> Result<Self, StoreError> {
        let source = StoreSource::from_gz_bytes(bytes)
            .map_err(|error| StoreError::InvalidSource(error.to_string()))?;
        Self::compile(&source)
    }

    /// Memory-map and validate a compiled schema archive.
    ///
    /// The archive must use the format version supported by this crate. The returned store keeps
    /// the mapping alive for as long as any borrowed view can exist.
    ///
    /// The mapped file must not be modified or truncated in place while the returned store is
    /// alive. Publish archive updates by writing a separate file and replacing the path atomically,
    /// as the archive writer does, or by using a new path.
    #[cfg(feature = "mmap")]
    pub fn from_file(path: &Path) -> Result<Self, StoreError> {
        let bytes = mmap_guard::map_file(path)?;
        Self::from_bytes(ArchiveBytes::Mapped(bytes))
    }

    /// Compile a raw schema store into process-owned archived bytes.
    pub fn compile(source: &StoreSource) -> Result<Self, StoreError> {
        let bytes = CompiledStore::compile(source)?.to_bytes()?;
        Self::from_bytes(ArchiveBytes::Owned(bytes))
    }

    /// Compile one named root and its dependencies into owned bytes.
    ///
    /// AVD Design also compiles EOS Config, which must be present in the source store.
    pub fn compile_schema(
        source: &StoreSource,
        schema_name: crate::SchemaName,
    ) -> Result<Self, StoreError> {
        let bytes = CompiledStore::compile_runtime_schema(source, schema_name)?.to_bytes()?;
        Self::from_bytes(ArchiveBytes::Owned(bytes))
    }

    /// Compile a source store and atomically write its archived runtime representation.
    #[cfg(feature = "dump_load_files")]
    pub fn compile_to_file(source: &StoreSource, destination: &Path) -> Result<(), StoreError> {
        CompiledStore::compile_to_file(source, destination)?;
        Ok(())
    }

    /// Validate archive bytes, retain their owner, and initialize process-local caches.
    fn from_bytes(bytes: ArchiveBytes) -> Result<Self, StoreError> {
        let archive = ArchiveCell::try_new(bytes, |bytes| {
            validate_header(bytes.as_ref())?;
            rkyv::access::<ArchivedCompiledStore, RkyvError>(bytes.as_ref())
                .map_err(|error| StoreError::InvalidArchive(error.to_string()))
                .and_then(|store| {
                    validate_integrity(store)?;
                    Ok(ArchiveRoot(store))
                })
        })?;
        let pattern_count = archive.borrow_dependent().0.strings.len();
        Ok(Self {
            archive,
            compiled_patterns: std::iter::repeat_with(OnceLock::new)
                .take(pattern_count)
                .collect(),
        })
    }

    /// Return the root schema view for a supported schema.
    pub fn get(&self, schema_name: crate::SchemaName) -> Option<SchemaView<'_>> {
        if schema_name == crate::SchemaName::AvdDesign {
            return self
                .archived()
                .avd_design_root
                .as_ref()
                .and_then(|schema| AvdDesignRootView::new(self, schema))
                .map(SchemaView::AvdDesignRoot);
        }
        self.archived()
            .roots
            .get(&schema_name)
            .copied()
            .map(|id| crate::views::schema_view(self, id))
    }

    /// Borrow the verified archive while its owned bytes or memory mapping remain retained.
    pub(crate) fn archived(&self) -> &ArchivedCompiledStore {
        self.archive.borrow_dependent().0
    }

    /// Compile a string schema's pattern on first use and cache either the regex or its error.
    ///
    /// The schema's string-table index selects the cache slot shared by subsequent lookups.
    pub(crate) fn pattern(&self, index: u32, pattern: &str) -> Result<&Regex, &str> {
        let Some(cell) = usize::try_from(index)
            .ok()
            .and_then(|index| self.compiled_patterns.get(index))
        else {
            return Err("string schema index is outside the pattern cache");
        };
        cell.get_or_init(|| crate::str::compile_pattern(pattern).map_err(|error| error.to_string()))
            .as_ref()
            .map_err(String::as_str)
    }
}

/// Error returned while compiling, loading, or validating a compiled schema store.
#[derive(Debug, derive_more::Display, derive_more::From)]
pub enum StoreError {
    /// The bytes do not carry the compiled-schema archive magic header.
    #[display("Input is not a compiled AVD schema archive")]
    NotArchive,
    /// The archive format version is not supported by this library.
    #[display("Unsupported compiled schema archive version {found}; expected {expected}")]
    UnsupportedVersion {
        /// Version encoded in the archive.
        found: u32,
        /// Version supported by this library.
        expected: u32,
    },
    /// The archive bytes or internal identifiers failed validation.
    #[display("Invalid compiled schema archive: {_0}")]
    InvalidArchive(String),
    /// The source schema store could not be deserialized.
    #[display("Invalid schema source: {_0}")]
    InvalidSource(String),
    /// A filesystem operation failed.
    #[from]
    Io(std::io::Error),
    /// Source-schema compilation or archive serialization failed.
    #[from]
    Compile(crate::compiled::CompileError),
}

fn validate_header(bytes: &[u8]) -> Result<(), StoreError> {
    if bytes.get(..ARCHIVE_MAGIC.len()) != Some(ARCHIVE_MAGIC) {
        return Err(StoreError::NotArchive);
    }
    if bytes.len() < ARCHIVE_HEADER_LENGTH {
        return Err(StoreError::InvalidArchive(
            "archive header is truncated".to_owned(),
        ));
    }
    let version_bytes: [u8; 4] = bytes
        .get(ARCHIVE_MAGIC.len()..ARCHIVE_MAGIC.len() + 4)
        .and_then(|bytes| bytes.try_into().ok())
        .ok_or(StoreError::NotArchive)?;
    let found = u32::from_le_bytes(version_bytes);
    if found != ARCHIVE_FORMAT_VERSION {
        return Err(StoreError::UnsupportedVersion {
            found,
            expected: ARCHIVE_FORMAT_VERSION,
        });
    }
    Ok(())
}

/// Validate every archived identifier before a public view can perform unchecked table lookup.
///
/// Keep this synchronized with every [`ArchivedSchemaId`] field added to the compiled model.
fn validate_integrity(store: &ArchivedCompiledStore) -> Result<(), StoreError> {
    for id in store.roots.values() {
        validate_schema_id(store, *id)?;
    }
    for schema in store.lists.iter() {
        if let Some(id) = schema.items.as_ref() {
            validate_schema_id(store, *id)?;
        }
    }
    for schema in store.dicts.iter() {
        for id in schema.keys.values() {
            validate_schema_id(store, *id)?;
        }
    }
    let expected_root = store.roots.get(&crate::SchemaName::AvdDesign);
    match (expected_root, store.avd_design_root.as_ref()) {
        (None, None) => {}
        (Some(ArchivedSchemaId::Dict(index)), Some(root)) if *index == root.schema => {
            if !matches!(root.selector_schema, ArchivedSchemaId::Dict(_)) {
                return Err(StoreError::InvalidArchive(
                    "Invalid selector dictionary reference for the AVD Design root".to_owned(),
                ));
            }
            validate_schema_id(store, root.selector_schema)?;
            for id in root.dynamic_keys.values() {
                validate_schema_id(store, *id)?;
            }
            let expected_config = store.roots.get(&crate::SchemaName::EosConfig);
            match (expected_config, root.structured_config_schema.as_ref()) {
                (Some(ArchivedSchemaId::Dict(config_index)), Some(config))
                    if config_index == config => {}
                _ => {
                    return Err(StoreError::InvalidArchive(
                        "Invalid EOS Config schema reference for the AVD Design root".to_owned(),
                    ));
                }
            }
        }
        _ => {
            return Err(StoreError::InvalidArchive(
                "Invalid AVD Design root".to_owned(),
            ));
        }
    }

    Ok(())
}

fn validate_schema_id(
    store: &ArchivedCompiledStore,
    id: ArchivedSchemaId,
) -> Result<(), StoreError> {
    let valid = match id {
        ArchivedSchemaId::Bool(index) => {
            usize::try_from(index.to_native()).is_ok_and(|index| index < store.bools.len())
        }
        ArchivedSchemaId::Int(index) => {
            usize::try_from(index.to_native()).is_ok_and(|index| index < store.ints.len())
        }
        ArchivedSchemaId::Str(index) => {
            usize::try_from(index.to_native()).is_ok_and(|index| index < store.strings.len())
        }
        ArchivedSchemaId::List(index) => {
            usize::try_from(index.to_native()).is_ok_and(|index| index < store.lists.len())
        }
        ArchivedSchemaId::Dict(index) => {
            usize::try_from(index.to_native()).is_ok_and(|index| index < store.dicts.len())
        }
    };
    if valid {
        Ok(())
    } else {
        Err(StoreError::InvalidArchive(format!(
            "schema id {id:?} is outside its typed table"
        )))
    }
}

#[cfg(test)]
mod tests {
    #[cfg(feature = "gzip")]
    use std::io::Write as _;

    use indexmap::IndexMap;
    #[cfg(feature = "gzip")]
    use serde_json::json;

    use super::*;
    use crate::SchemaView;
    use crate::compiled::CompiledStore;
    use crate::compiled::SchemaId;
    #[test]
    fn constructors_reject_non_archives_versions_and_invalid_ids() {
        assert!(matches!(
            Store::from_bytes(ArchiveBytes::Owned(rkyv::util::AlignedVec::new())),
            Err(StoreError::NotArchive)
        ));

        let mut truncated = rkyv::util::AlignedVec::new();
        truncated.extend_from_slice(ARCHIVE_MAGIC);
        assert!(matches!(
            Store::from_bytes(ArchiveBytes::Owned(truncated)),
            Err(StoreError::InvalidArchive(_))
        ));

        let mut versioned = CompiledStore::default().to_bytes().unwrap();
        versioned[ARCHIVE_MAGIC.len()..ARCHIVE_MAGIC.len() + 4]
            .copy_from_slice(&(ARCHIVE_FORMAT_VERSION + 1).to_le_bytes());
        assert!(matches!(
            Store::from_bytes(ArchiveBytes::Owned(versioned)),
            Err(StoreError::UnsupportedVersion { .. })
        ));

        let invalid = CompiledStore {
            roots: IndexMap::from_iter([(crate::SchemaName::CvDeploy, SchemaId::Dict(0))]),
            ..Default::default()
        }
        .to_bytes()
        .unwrap();
        assert!(matches!(
            Store::from_bytes(ArchiveBytes::Owned(invalid)),
            Err(StoreError::InvalidArchive(_))
        ));
    }

    #[test]
    fn selected_runtime_compilation_includes_only_required_roots() {
        let source = StoreSource::from_json(
            r#"{
            "avd_design": {"type": "dict", "keys": {
                "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}}
            }},
            "eos_config": {"type": "dict", "keys": {"hostname": {"type": "str"}}},
            "cv_deploy": {"type": "dict"}
        }"#,
        )
        .unwrap();
        let selected = Store::compile_schema(&source, crate::SchemaName::AvdDesign).unwrap();
        let Some(SchemaView::AvdDesignRoot(root)) = selected.get(crate::SchemaName::AvdDesign)
        else {
            panic!("AVD Design root should be present")
        };
        assert!(matches!(
            root.structured_config_schema().key("hostname"),
            Some(SchemaView::Str(_))
        ));
        assert!(selected.get(crate::SchemaName::EosConfig).is_some());
        assert!(selected.get(crate::SchemaName::CvDeploy).is_none());
        assert!(Store::compile_schema(&source, crate::SchemaName::EosConfig).is_ok());
    }

    #[test]
    fn runtime_archives_reject_invalid_selector_dictionary_references() {
        let source = StoreSource::from_json(
            r#"{"avd_design": {"type": "dict"}, "eos_config": {"type": "dict",
                "keys": {"enabled": {"type": "bool"}}}}"#,
        )
        .unwrap();
        let compiled = CompiledStore::compile(&source).unwrap();
        for id in [SchemaId::Dict(u32::MAX), SchemaId::Bool(0)] {
            let mut invalid = compiled.clone();
            invalid.avd_design_root.as_mut().unwrap().selector_schema = id;
            assert!(matches!(
                Store::from_bytes(ArchiveBytes::Owned(invalid.to_bytes().unwrap())),
                Err(StoreError::InvalidArchive(_))
            ));
        }
    }

    #[test]
    fn runtime_archives_require_the_compiled_structured_config_reference() {
        let source = StoreSource::from_json(
            r#"{
            "avd_design": {"type": "dict", "keys": {
                "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}}
            }},
            "eos_config": {"type": "dict", "keys": {"hostname": {"type": "str"}}}
        }"#,
        )
        .unwrap();
        let compiled = CompiledStore::compile(&source).unwrap();
        let store = Store::from_bytes(ArchiveBytes::Owned(compiled.to_bytes().unwrap())).unwrap();
        let Some(SchemaView::AvdDesignRoot(root)) = store.get(crate::SchemaName::AvdDesign) else {
            panic!("AVD Design root should be present")
        };
        assert!(matches!(
            root.structured_config_schema().key("hostname"),
            Some(SchemaView::Str(_))
        ));
        for index in [
            None,
            Some(u32::MAX),
            compiled
                .roots
                .get(&crate::SchemaName::AvdDesign)
                .and_then(|id| match id {
                    SchemaId::Dict(index) => Some(*index),
                    _ => None,
                }),
        ] {
            let mut invalid = compiled.clone();
            invalid
                .avd_design_root
                .as_mut()
                .unwrap()
                .structured_config_schema = index;
            assert!(matches!(
                Store::from_bytes(ArchiveBytes::Owned(invalid.to_bytes().unwrap())),
                Err(StoreError::InvalidArchive(_))
            ));
        }
        for root_index in [None, Some(u32::MAX)] {
            let mut invalid = compiled.clone();
            if let Some(root_index) = root_index {
                invalid.avd_design_root.as_mut().unwrap().schema = root_index;
            } else {
                invalid.avd_design_root = None;
            }
            assert!(matches!(
                Store::from_bytes(ArchiveBytes::Owned(invalid.to_bytes().unwrap())),
                Err(StoreError::InvalidArchive(_))
            ));
        }
        let mut invalid = compiled.clone();
        invalid
            .avd_design_root
            .as_mut()
            .unwrap()
            .dynamic_keys
            .insert(crate::DynamicKeySource::NodeTypes, SchemaId::Dict(u32::MAX));
        assert!(matches!(
            Store::from_bytes(ArchiveBytes::Owned(invalid.to_bytes().unwrap())),
            Err(StoreError::InvalidArchive(_))
        ));
        let mut invalid_config = compiled.clone();
        invalid_config
            .roots
            .insert(crate::SchemaName::EosConfig, SchemaId::Str(0));
        assert!(matches!(
            Store::from_bytes(ArchiveBytes::Owned(invalid_config.to_bytes().unwrap())),
            Err(StoreError::InvalidArchive(_))
        ));
        let without_prefixes = StoreSource::from_json(
            r#"{"avd_design": {"type": "dict"}, "eos_config": {"type": "dict"}}"#,
        )
        .unwrap();
        let mut without_prefixes = CompiledStore::compile(&without_prefixes).unwrap();
        assert!(
            Store::from_bytes(ArchiveBytes::Owned(without_prefixes.to_bytes().unwrap())).is_ok()
        );
        without_prefixes
            .avd_design_root
            .as_mut()
            .unwrap()
            .structured_config_schema = None;
        assert!(matches!(
            Store::from_bytes(ArchiveBytes::Owned(without_prefixes.to_bytes().unwrap())),
            Err(StoreError::InvalidArchive(_))
        ));
        let selected =
            CompiledStore::compile_schema(&source, crate::SchemaName::AvdDesign).unwrap();
        assert!(matches!(
            Store::from_bytes(ArchiveBytes::Owned(selected.to_bytes().unwrap())),
            Err(StoreError::InvalidArchive(_))
        ));
    }

    #[cfg(feature = "gzip")]
    #[test]
    fn gzip_source_constructor_compiles_runtime_store() {
        let source =
            json!({"cv_deploy": {"type": "dict", "keys": {"value": {"type": "bool"}}}}).to_string();
        let mut encoder = flate2::write::GzEncoder::new(Vec::new(), flate2::Compression::fast());
        encoder.write_all(source.as_bytes()).unwrap();
        let bytes = encoder.finish().unwrap();
        let store = Store::from_gz_bytes(&bytes).unwrap();
        assert!(matches!(
            store.get(crate::SchemaName::CvDeploy),
            Some(SchemaView::Dict(_))
        ));
    }

    #[cfg(feature = "mmap")]
    #[test]
    fn file_constructor_maps_archives() {
        let archive =
            std::env::temp_dir().join(format!("archive-runtime-{}.rkyv", std::process::id()));

        let source_model = StoreSource::from_json(r#"{
            "cv_deploy": {"type": "dict"},
            "eos_designs": {"type": "dict", "keys": {
                "custom_structured_configuration_prefix": {"type": "list", "items": {"type": "str"}, "default": ["custom_"]}
            }},
            "eos_cli_config_gen": {"type": "dict", "keys": {"value": {"type": "str"}}}
        }"#).unwrap();
        let bytes = CompiledStore::compile(&source_model)
            .unwrap()
            .to_bytes()
            .unwrap();
        std::fs::write(&archive, bytes.as_slice()).unwrap();
        let mapped_store = Store::from_file(&archive).unwrap();
        assert!(matches!(
            mapped_store.get(crate::SchemaName::CvDeploy),
            Some(SchemaView::Dict(_))
        ));

        assert_eq!(
            mapped_store
                .get_schema_info(crate::SchemaName::AvdDesign, &["custom_value".into()], None)
                .unwrap(),
            Some(crate::SchemaInfo {
                schema_type: "str",
                primary_key: None
            })
        );

        std::fs::remove_file(archive).unwrap();
    }
}
