// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Typed fragment collection with shared merging and validation.
//!
//! Adding a fragment stores its input and extends the merge graph. Eager YAML
//! fragments retain their input text and an AST with collection compaction enabled.
//! Deferred adapters materialize values when assembly requests selector or full
//! schema projections. AVD Design assembly borrows stored values in both passes.
//! Other schemas use combined validation of the merged device roots.
//!
//! ```
//! use avd_inventory::{Inventory, ValidationOptions, YamlFragment};
//! use avdschema::Store;
//!
//! let schema = Store::from_json(r#"{"cv_deploy":{"type":"dict","keys":{
//!     "mtu":{"type":"int"}
//! }}}"#).expect("schema should compile");
//! let mut inventory = Inventory::<YamlFragment>::new();
//! inventory.add_fragment(YamlFragment {
//!     yaml: "mtu: '1500'".into(),
//!     source: "fixture-a".into(),
//!     devices: vec!["leaf1".into(), "leaf2".into()],
//!     merge: Default::default(),
//! })?;
//! let output = inventory.merge_and_validate(&schema, &ValidationOptions::new(avdschema::SchemaName::CvDeploy))?;
//! assert!(!output.has_errors());
//! assert_eq!(output.devices["leaf1"].validated_data.as_deref(), Some(r#"{"mtu":1500}"#));
//! # Ok::<(), Box<dyn std::error::Error>>(())
//! ```
//!
//! Formats cannot be mixed:
//!
//! ```compile_fail,E0308
//! use avd_inventory::{Inventory, JsonFragment, YamlFragment};
//! let mut inventory = Inventory::<YamlFragment>::new();
//! inventory.add_fragment(JsonFragment {
//!     json: "{}".into(), source: "fixture".into(), devices: vec![],
//!     merge: Default::default(),
//! });
//! ```

mod errors;
mod fragments;
mod graph;
mod issues;
mod json;
mod phases;
mod staged;

use std::num::NonZeroUsize;
use std::sync::Arc;

use avdschema::Store;
pub use errors::AddFragmentError;
pub use errors::FragmentErrorKind;
pub use errors::ValidationError;
pub use fragments::FragmentSchema;
pub use fragments::InventoryFragment;
pub use fragments::JsonFragment;
pub use fragments::ParsedFragment;
pub use fragments::ParsedYamlFragment;
pub use fragments::PyValueFragment;
pub use fragments::YamlFragment;
use graph::MergeGraph;
use indexmap::IndexMap;
pub use issues::IssueKind;
pub use issues::IssueSeverity;
pub use issues::ValidationIssue;
use phases::Inputs;
use phases::Validated;
use schema_merge::MergeOptions;
use schema_merge::MergeableValue as _;
pub use staged::AvdDesignOutput;
pub use staged::FragmentDiagnostic;
pub use staged::FragmentPass;
use validation::Configuration;
use validation::ValidationResult;

/// Identity of a fragment within one inventory, independent of its source identifier.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FragmentId(usize);

/// Inventory-wide schema and validation settings.
#[derive(Debug, Clone)]
pub struct ValidationOptions {
    /// Schema selected from the supplied schema store.
    pub schema_name: avdschema::SchemaName,
    /// Validation behavior. Coerced output is always enabled internally.
    pub validation: Configuration,
    /// Maximum validation workers for this operation. `None` uses available parallelism.
    ///
    /// Set this to the Python service's validation worker limit. A value of one
    /// runs validation on the calling thread without creating a pool.
    pub validation_threads: Option<NonZeroUsize>,
}

impl ValidationOptions {
    /// Select a schema with default validation behavior and available parallelism.
    pub fn new(schema_name: avdschema::SchemaName) -> Self {
        Self {
            schema_name,
            validation: Configuration::default(),
            validation_threads: None,
        }
    }
}

/// Owned merge and validation results, safe to return after parsed inputs are dropped.
#[derive(Debug)]
pub struct ValidationOutput {
    /// Per-device results. AVD Design roots share only when their fragment history and resolver match.
    pub devices: IndexMap<String, Arc<DeviceOutput>>,
    /// AVD Design fragment findings. Any error here withholds the complete inventory.
    pub fragment_diagnostics: Vec<FragmentDiagnostic>,
}

impl ValidationOutput {
    /// Whether any device has input validation errors.
    ///
    /// Callers must gate their common build stage on this inventory-wide result.
    pub fn has_errors(&self) -> bool {
        self.fragment_diagnostics
            .iter()
            .any(|diagnostic| !diagnostic.result.errors.is_empty())
            || self
                .devices
                .values()
                .any(|output| !output.validation.errors.is_empty())
    }
}

/// Validation feedback and JSON for one distinct merged device root.
#[derive(Debug)]
pub struct DeviceOutput {
    /// Combined validation findings, or post-merge consistency findings for AVD Design.
    pub validation: ValidationResult,
    /// Validated JSON. For AVD Design, any validation error withholds all device data.
    pub validated_data: Option<String>,
}

/// A collecting inventory accepting only one fragment format.
///
/// `merge_and_validate` consumes the inventory. Merge and validation phases remain private;
/// no self-referential owner is needed because the parsed inputs stay local to `merge_and_validate`.
#[derive(Debug)]
pub struct Inventory<F: InventoryFragment> {
    inputs: Inputs<F>,
}

impl<F: InventoryFragment> Default for Inventory<F> {
    fn default() -> Self {
        Self::new()
    }
}

impl<F: InventoryFragment> Inventory<F> {
    /// Create an empty inventory.
    pub fn new() -> Self {
        Self {
            inputs: Inputs {
                fragments: Vec::new(),
                graph: MergeGraph::default(),
            },
        }
    }

    /// Prepare and collect a fragment, preserving insertion order per device.
    /// Eager formats decode here; deferred formats retain their source for later loads.
    ///
    /// Duplicate device names in one fragment count once. An empty device list
    /// applies to no devices. Repeated source identifiers are allowed. Rejected
    /// input leaves the inventory unchanged; recovered YAML trees are not accepted.
    pub fn add_fragment(&mut self, fragment: F) -> Result<FragmentId, AddFragmentError> {
        let parsed = fragment.decode()?;
        if F::root(&parsed.value).is_some_and(|value| !value.is_mapping()) {
            return Err(AddFragmentError {
                source: parsed.source,
                devices: parsed.devices,
                kind: FragmentErrorKind::RootNotMapping,
            });
        }
        let id = FragmentId(self.inputs.fragments.len());
        self.inputs.graph.add(id, &parsed.devices);
        self.inputs.fragments.push(StoredFragment {
            value: parsed.value,
            source: parsed.source,
            devices: parsed.devices,
            merge: parsed.merge,
        });
        Ok(id)
    }

    /// Consume the inventory, merge and validate device variables, and encode JSON.
    ///
    /// AVD Design conforms and merges selectors and full fragments, then checks merged
    /// roots for consistency. Other schemas use combined validation on distinct merged roots. Findings remain structured output. Call
    /// [`ValidationOutput::has_errors`] before continuing with a common build stage.
    /// Inputs cannot be added after this call because it consumes `self`.
    ///
    /// ```compile_fail,E0382
    /// # use avd_inventory::{Inventory, ValidationOptions, YamlFragment};
    /// # use avdschema::Store;
    /// # fn example(store: &Store, fragment: YamlFragment) {
    /// let mut inventory = Inventory::<YamlFragment>::new();
    /// let _ = inventory.merge_and_validate(store, &ValidationOptions::new(avdschema::SchemaName::CvDeploy));
    /// inventory.add_fragment(fragment);
    /// # }
    /// ```
    pub fn merge_and_validate(
        self,
        store: &Store,
        options: &ValidationOptions,
    ) -> Result<ValidationOutput, ValidationError> {
        if options.schema_name == avdschema::SchemaName::AvdDesign {
            return self
                .resolve_avd_design(store, options)?
                .into_json(F::encode_json);
        }
        let inputs = self.seal();
        let merged = inputs.merge(store, options)?;
        let Validated { roots, devices } = merged.validate(store, options)?;
        let devices = devices
            .iter()
            .map(|(device, root)| {
                // Every device head is retained as a terminal root by the private merge graph.
                #[allow(
                    clippy::indexing_slicing,
                    reason = "Every device head is a retained terminal root"
                )]
                (device.clone(), Arc::clone(&roots[root]))
            })
            .collect();
        Ok(ValidationOutput {
            devices,
            fragment_diagnostics: Vec::new(),
        })
    }

    /// Resolve and validate AVD Design device inputs, keeping the merged values borrowed.
    ///
    /// Merges selector projections, then conforms and merges the full fragments. Runs consistency
    /// once per distinct merged device root. Any validation error withholds all device inputs.
    /// Always uses the AVD Design schema from `store`; options supply the policy and worker limit.
    pub fn resolve_avd_design(
        &self,
        store: &Store,
        options: &ValidationOptions,
    ) -> Result<AvdDesignOutput<'_, F::Value<'_>>, ValidationError> {
        let Some(avdschema::SchemaView::AvdDesignRoot(root)) =
            store.get(avdschema::SchemaName::AvdDesign)
        else {
            return Err(ValidationError::Schema(
                avdschema::SchemaPathError::InvalidSchemaName(avdschema::SchemaName::AvdDesign),
            ));
        };
        staged::resolve_avd_design(&self.inputs, root, options)
    }

    fn seal(self) -> Inputs<F> {
        self.inputs
    }
}

#[derive(Debug)]
pub(crate) struct StoredFragment<V> {
    value: V,
    source: Arc<str>,
    devices: Vec<String>,
    merge: MergeOptions,
}

#[cfg(test)]
mod tests;
