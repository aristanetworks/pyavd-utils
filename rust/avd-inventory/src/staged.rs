// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::collections::HashMap;
use std::sync::Arc;

use avdschema::AvdDesignRootView;
use avdschema::DictView;
use avdschema::RootKeyResolver;
use avdschema::SchemaPathError;
use avdschema::SchemaView;
use indexmap::IndexMap;
use indexmap::IndexSet;
use schema_data::SchemaDataValue as _;
use schema_merge::DataValue;
use schema_merge::MergeSchema;
use schema_merge::MergedValue;
use validation::ValidatableMapping as _;
use validation::ValidatableValue as _;
use validation::ValidationOutput;
use validation::ValidationResult;
use validation::validate_conformance;
use validation::validate_conformance_with_root_key_resolver;
use validation::validate_consistency_with_root_key_resolver;

use crate::DeviceOutput;
use crate::FragmentId;
use crate::InventoryFragment;
use crate::ValidationError;
use crate::ValidationIssue;
use crate::ValidationOptions;
use crate::graph::MergeGraph;
use crate::graph::StepId;
use crate::issues::append_issues;
use crate::phases::Inputs;
use crate::phases::map_ordered;

/// The conformance pass that produced a fragment's diagnostics.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FragmentPass {
    /// The fragment's contribution to the effective root selectors.
    Selectors,
    /// The full fragment under its applicable root key resolver.
    Full,
}

/// Diagnostics for a fragment under one applicable validation scope.
#[derive(Debug)]
pub struct FragmentDiagnostic {
    /// Identity of the original fragment in the collecting inventory.
    pub fragment: FragmentId,
    /// Source of the original fragment.
    pub source: Arc<str>,
    /// Devices for which these diagnostics apply.
    pub devices: Vec<String>,
    /// Pass that produced the diagnostics.
    pub pass: FragmentPass,
    /// Findings with their original YAML locations.
    pub result: ValidationResult,
}

/// Borrowed AVD Design inputs and diagnostics. Keep the inventory alive while using the values.
#[derive(Debug)]
pub struct AvdDesignOutput<'input, V: schema_merge::MergeBackend> {
    fragment_diagnostics: Vec<FragmentDiagnostic>,
    selectors: Option<DeviceRoots<'input, V>>,
    inputs: Option<CheckedInputs<'input, V>>,
}

impl<'input, V: schema_merge::MergeBackend> AvdDesignOutput<'input, V> {
    /// Full-fragment findings, or selector findings if the selector pass failed.
    pub fn fragment_diagnostics(&self) -> &[FragmentDiagnostic] {
        &self.fragment_diagnostics
    }

    /// Whether fragment conformance or post-merge consistency blocked inventory assembly.
    pub fn has_errors(&self) -> bool {
        self.fragment_diagnostics
            .iter()
            .any(|diagnostic| !diagnostic.result.errors.is_empty())
            || self.inputs.as_ref().is_some_and(CheckedInputs::has_errors)
    }

    /// Effective selectors for this device, when any fragments supplied selectors.
    ///
    /// Returns `None` for unknown devices, failed selector conformance, or a device
    /// using schema defaults with no selector declarations.
    pub fn selectors_for_device(&self, device: &str) -> Option<&MergedValue<'_, V>> {
        self.selectors.as_ref()?.get(device)
    }

    /// The merged, validated inputs for this device. Any error withholds all device inputs.
    pub fn inputs_for_device(&self, device: &str) -> Option<&MergedValue<'_, V>> {
        self.inputs.as_ref()?.data.get(device)
    }

    /// Post-merge consistency result. Devices that share a merged root share this result.
    pub fn consistency_for_device(&self, device: &str) -> Option<&ValidationResult> {
        let inputs = self.inputs.as_ref()?;
        inputs.results.get(inputs.data.devices.get(device)?)
    }

    /// Report validation issues for the entire inventory in a common format.
    ///
    /// Each issue lists the devices affected by the same fragment finding or shared
    /// merged result. Errors and warnings are available even when device inputs are blocked.
    pub fn validation_issues(&self) -> Vec<ValidationIssue> {
        let mut issues = Vec::new();
        for fragment in &self.fragment_diagnostics {
            append_issues(
                &mut issues,
                &fragment.result,
                &fragment.devices,
                Some(&fragment.source),
            );
        }
        if let Some(inputs) = &self.inputs {
            let mut groups = IndexMap::<_, (Vec<String>, &ValidationResult)>::new();
            for (device, step) in &inputs.data.devices {
                if let Some(result) = inputs.results.get(step)
                    && !(result.errors.is_empty() && result.warnings.is_empty())
                {
                    groups
                        .entry(*step)
                        .or_insert_with(|| (Vec::new(), result))
                        .0
                        .push(device.clone());
                }
            }
            for (_, (devices, result)) in groups {
                append_issues(&mut issues, result, &devices, None);
            }
        }
        issues
    }

    #[allow(
        clippy::indexing_slicing,
        reason = "Every device points to a retained terminal root"
    )]
    pub(crate) fn into_json(
        self,
        encode: impl Fn(&MergedValue<'input, V>) -> Result<String, serde_json::Error>,
    ) -> Result<crate::ValidationOutput, ValidationError> {
        let devices = if let Some(inputs) = self.inputs {
            let CheckedInputs { data, results } = inputs;
            let roots = results
                .into_iter()
                .map(|(id, validation)| {
                    let validated_data = data
                        .roots
                        .get(&id)
                        .map(&encode)
                        .transpose()
                        .map_err(ValidationError::Json)?;
                    Ok((
                        id,
                        Arc::new(DeviceOutput {
                            validation,
                            validated_data,
                        }),
                    ))
                })
                .collect::<Result<IndexMap<_, _>, ValidationError>>()?;
            data.devices
                .into_iter()
                .map(|(device, id)| (device, roots[&id].clone()))
                .collect()
        } else {
            IndexMap::new()
        };
        Ok(crate::ValidationOutput {
            devices,
            fragment_diagnostics: self.fragment_diagnostics,
        })
    }
}

#[derive(Debug)]
struct DeviceRoots<'input, V: schema_merge::MergeBackend> {
    roots: IndexMap<StepId, MergedValue<'input, V>>,
    devices: IndexMap<String, StepId>,
}

impl<V: schema_merge::MergeBackend> DeviceRoots<'_, V> {
    fn get(&self, device: &str) -> Option<&MergedValue<'_, V>> {
        self.roots.get(self.devices.get(device)?)
    }
}

#[derive(Debug)]
struct CheckedInputs<'input, V: schema_merge::MergeBackend> {
    data: DeviceRoots<'input, V>,
    results: IndexMap<StepId, ValidationResult>,
}

impl<V: schema_merge::MergeBackend> CheckedInputs<'_, V> {
    fn has_errors(&self) -> bool {
        self.results
            .values()
            .any(|result| !result.errors.is_empty())
    }
}

/// Index of a distinct resolver within one inventory build.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct ResolverId(usize);

#[derive(Clone, Copy)]
enum MergeView<'a, 'store, 'names> {
    Selectors(DictView<'store>),
    Full(&'a RootKeyResolver<'store, 'names>),
}

impl MergeSchema for MergeView<'_, '_, '_> {
    fn primary_key(&self, path: &[String]) -> Result<Option<&str>, SchemaPathError> {
        let schema = match self {
            Self::Selectors(view) => view.schema_at_path(path),
            Self::Full(resolver) => resolver.schema_at_path(path),
        }?;
        Ok(match schema {
            Some(SchemaView::List(list)) => list.primary_key(),
            _ => None,
        })
    }
}

#[allow(
    clippy::indexing_slicing,
    clippy::expect_used,
    reason = "Both graphs refer only to collected fragments and successfully projected or conformed values"
)]
pub(crate) fn resolve_avd_design<'input, F: InventoryFragment>(
    inputs: &'input Inputs<F>,
    root: AvdDesignRootView<'_>,
    options: &ValidationOptions,
) -> Result<AvdDesignOutput<'input, F::Value<'input>>, ValidationError> {
    let active: IndexSet<_> = inputs
        .graph
        .steps
        .iter()
        .map(|step| step.fragment)
        .collect();
    let mut selector_config = options.validation.clone();
    selector_config.omit_unknown_keys_on_root_dict = true;
    selector_config.warn_eos_config_keys = false;
    let selector_schema = root.selector_dict();
    let projected = validate_fragments(
        inputs,
        active.into_iter().map(|id| (id, ())),
        options,
        |()| crate::FragmentSchema::Selectors(selector_schema),
        |(), value| {
            validate_conformance(
                root.store(),
                SchemaView::Dict(selector_schema),
                value,
                Some(&selector_config),
            )
        },
    )?;
    if projected
        .iter()
        .any(|(_, output)| !output.result.errors.is_empty())
    {
        let fragment_diagnostics = projected
            .into_iter()
            .filter_map(|((id, ()), output)| {
                diagnostic(inputs, id, FragmentPass::Selectors, |_| true, output.result)
            })
            .collect();
        return Ok(AvdDesignOutput {
            fragment_diagnostics,
            selectors: None,
            inputs: None,
        });
    }
    let projections: IndexMap<_, _> = projected
        .into_iter()
        .filter_map(|((id, ()), output)| {
            let value = output.coerced?;
            value.as_mapping()?.iter().next()?;
            Some((id, value))
        })
        .collect();
    let selector_graph = inputs.graph.project(|id| projections.contains_key(&id));
    let selector_roots = inputs.merge_graph(&selector_graph, |_, id| {
        (
            projections[&id].clone(),
            MergeView::Selectors(selector_schema),
        )
    })?;
    drop(projections);

    let overrides = options.validation.dynamic_key_overrides.as_deref();
    let default_selectors = serde_json::Map::new();
    let mut resolver_ids = HashMap::with_capacity(selector_roots.len() + 1);
    let mut resolvers = IndexSet::with_capacity(selector_roots.len() + 1);
    for (&history, value) in &selector_roots {
        let mapping = DataValue::Merged(value)
            .as_mapping()
            .expect("selector roots are mappings");
        let (id, _) = resolvers.insert_full(root.root_key_resolver(mapping, overrides));
        resolver_ids.insert(Some(history), ResolverId(id));
    }
    if selector_graph.devices.len() < inputs.graph.devices.len() {
        let (id, _) = resolvers.insert_full(root.root_key_resolver(&default_selectors, overrides));
        resolver_ids.insert(None, ResolverId(id));
    }
    let resolver_for = |device: &str| resolver_ids[&selector_graph.devices.get(device).copied()];
    let (graph, contexts) = inputs.graph.scoped(resolver_for);
    let (merged, fragment_diagnostics) =
        merge_full_fragments(inputs, graph, &contexts, resolver_for, &resolvers, options)?;
    let checked = merged
        .map(|data| check_consistency(data, &contexts, &resolvers, options))
        .transpose()?;
    drop(resolvers);
    Ok(AvdDesignOutput {
        fragment_diagnostics,
        selectors: Some(DeviceRoots {
            roots: selector_roots,
            devices: selector_graph.devices,
        }),
        inputs: checked,
    })
}

type FullPassOutput<'input, V> = (Option<DeviceRoots<'input, V>>, Vec<FragmentDiagnostic>);

#[allow(
    clippy::indexing_slicing,
    reason = "Scoped graph keys refer to conformed fragments and existing resolvers"
)]
fn merge_full_fragments<'input, F: InventoryFragment>(
    inputs: &'input Inputs<F>,
    graph: MergeGraph,
    contexts: &[ResolverId],
    resolver_for: impl Fn(&str) -> ResolverId,
    resolvers: &IndexSet<RootKeyResolver<'_, '_>>,
    options: &ValidationOptions,
) -> Result<FullPassOutput<'input, F::Value<'input>>, ValidationError> {
    let work: IndexSet<_> = graph
        .steps
        .iter()
        .zip(contexts)
        .map(|(step, &context)| (step.fragment, context))
        .collect();
    let conformed = validate_fragments(
        inputs,
        work,
        options,
        |context: ResolverId| crate::FragmentSchema::Resolved(&resolvers[context.0]),
        |context, value| {
            validate_conformance_with_root_key_resolver(
                &resolvers[context.0],
                value,
                Some(&options.validation),
            )
        },
    )?;
    let mut fragment_diagnostics = Vec::new();
    let mut fragments = IndexMap::new();
    for ((id, context), output) in conformed {
        if let Some(diagnostic) = diagnostic(
            inputs,
            id,
            FragmentPass::Full,
            |device| resolver_for(device) == context,
            output.result,
        ) {
            fragment_diagnostics.push(diagnostic);
        }
        if let Some(value) = output.coerced {
            fragments.insert((id, context), value);
        }
    }
    let roots = if fragment_diagnostics
        .iter()
        .any(|diagnostic| !diagnostic.result.errors.is_empty())
    {
        None
    } else {
        let roots = inputs.merge_graph(&graph, |step, id| {
            let context = contexts[step];
            (
                fragments[&(id, context)].clone(),
                MergeView::Full(&resolvers[context.0]),
            )
        })?;
        Some(DeviceRoots {
            roots,
            devices: graph.devices,
        })
    };
    Ok((roots, fragment_diagnostics))
}

#[allow(
    clippy::indexing_slicing,
    reason = "Each terminal merge step has a resolver assigned by the scoped graph"
)]
fn check_consistency<'input, V: schema_merge::MergeBackend>(
    data: DeviceRoots<'input, V>,
    contexts: &[ResolverId],
    resolvers: &IndexSet<RootKeyResolver<'_, '_>>,
    options: &ValidationOptions,
) -> Result<CheckedInputs<'input, V>, ValidationError>
where
    MergedValue<'input, V>: Sync,
{
    let results = map_ordered(data.roots.iter().collect(), options, |(&step, value)| {
        let resolver = &resolvers[contexts[step].0];
        (
            step,
            validate_consistency_with_root_key_resolver(resolver, value, Some(&options.validation)),
        )
    })?;
    let mut checked = CheckedInputs {
        data,
        results: results.into_iter().collect(),
    };
    if checked.has_errors() {
        checked.data.roots.clear();
    }
    Ok(checked)
}

type FragmentResult<'input, V, C> = ((FragmentId, C), ValidationOutput<MergedValue<'input, V>>);

#[allow(
    clippy::indexing_slicing,
    reason = "Every validation request references a collected fragment"
)]
fn validate_fragments<
    'input,
    'scope,
    'store: 'scope,
    'names: 'scope,
    F: InventoryFragment,
    C: Send + Copy,
>(
    inputs: &'input Inputs<F>,
    requests: impl IntoIterator<Item = (FragmentId, C)>,
    options: &ValidationOptions,
    schema: impl Fn(C) -> crate::FragmentSchema<'scope, 'store, 'names>,
    validate: impl Fn(
        C,
        &MergedValue<'input, F::Value<'input>>,
    ) -> ValidationOutput<MergedValue<'input, F::Value<'input>>>
    + Send
    + Sync,
) -> Result<Vec<FragmentResult<'input, F::Value<'input>, C>>, ValidationError> {
    let values = requests
        .into_iter()
        .map(|(id, context)| {
            Ok((
                (id, context),
                MergedValue::new(F::load(&inputs.fragments[id.0].value, schema(context))?),
            ))
        })
        .collect::<Result<Vec<_>, ValidationError>>()?;
    map_ordered(values, options, |(key, value)| {
        (key, validate(key.1, &value))
    })
}

#[allow(
    clippy::indexing_slicing,
    reason = "The validation work refers only to collected fragment IDs"
)]
fn diagnostic<F: InventoryFragment>(
    inputs: &Inputs<F>,
    id: FragmentId,
    pass: FragmentPass,
    applies_to: impl Fn(&str) -> bool,
    result: ValidationResult,
) -> Option<FragmentDiagnostic> {
    if result.errors.is_empty() && result.warnings.is_empty() && result.infos.is_empty() {
        return None;
    }
    let fragment = &inputs.fragments[id.0];
    let devices: IndexSet<_> = fragment
        .devices
        .iter()
        .filter(|device| applies_to(device))
        .cloned()
        .collect();
    Some(FragmentDiagnostic {
        fragment: id,
        source: fragment.source.clone(),
        devices: devices.into_iter().collect(),
        pass,
        result,
    })
}
