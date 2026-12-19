// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Archived schema validation walker.
//!
//! This strategy validates every child and optionally reconstructs the complete
//! coerced value. Schema modules validate
//! individual nodes and edges; recursive walking, path handling, diagnostics,
//! and output ownership stay here.

use std::borrow::Borrow as _;
use std::ops::ControlFlow;

use avdschema::AvdDesignRootView;
use avdschema::DictView;
use avdschema::DynamicKeyOverrides;
use avdschema::KeyResolution;
use avdschema::ListView;
use avdschema::ResolvedRootKeys;
use avdschema::RootKeyResolver;
use avdschema::SchemaView;
use avdschema::Store;

use crate::context::Context;
use crate::context::ValidationState;
use crate::feedback::Type;
use crate::feedback::Violation;
use crate::validatable::ValidatableMappingPair as _;
use crate::validatable::ValidatableSequence as _;
use crate::validatable::ValidatableSequenceItem as _;
use crate::validatable::ValidatableValue;
use crate::validation::NodeValidation;
use crate::validation::conformance;
use crate::validation::consistency;

/// Dictionary behavior shared by ordinary schemas and the AVD Design root.
trait DictionarySchema<'store>: Copy {
    fn dict(self) -> DictView<'store>;
    fn has_schema_keys(self) -> bool;
    fn resolve_key<'names, 'data: 'names, M: crate::validatable::ValidatableMapping<'data>>(
        self,
        key: &str,
        _input: &'names M,
        _overrides: Option<&'names DynamicKeyOverrides>,
        _prepared_resolver: Option<&RootKeyResolver<'store, '_>>,
        _input_resolver: &mut Option<RootKeyResolver<'store, 'names>>,
        _selected: &mut ResolvedRootKeys,
    ) -> Option<KeyResolution<'store>>
    where
        'store: 'names,
    {
        self.dict().key(key).map(KeyResolution::Schema)
    }
}

impl<'store> DictionarySchema<'store> for DictView<'store> {
    fn dict(self) -> DictView<'store> {
        self
    }
    fn has_schema_keys(self) -> bool {
        self.has_schema_keys()
    }
}

impl<'store> DictionarySchema<'store> for AvdDesignRootView<'store> {
    fn dict(self) -> DictView<'store> {
        self.dict()
    }
    fn has_schema_keys(self) -> bool {
        self.has_schema_keys()
    }
    fn resolve_key<'names, 'data: 'names, M: crate::validatable::ValidatableMapping<'data>>(
        self,
        key: &str,
        input: &'names M,
        overrides: Option<&'names DynamicKeyOverrides>,
        prepared_resolver: Option<&RootKeyResolver<'store, '_>>,
        input_resolver: &mut Option<RootKeyResolver<'store, 'names>>,
        selected: &mut ResolvedRootKeys,
    ) -> Option<KeyResolution<'store>>
    where
        'store: 'names,
    {
        self.dict().key(key).map(KeyResolution::Schema).or_else(|| {
            let resolver = match prepared_resolver {
                Some(resolver) => resolver,
                None => input_resolver.get_or_insert_with(|| {
                    self.root_key_resolver(input.as_schema_data_mapping(), overrides)
                }),
            };
            resolver.select_non_static(key, selected)
        })
    }
}

/// Selects the rule groups for the entire walk, independently of relaxed validation.
pub(crate) enum ValidationPass {
    /// Runs conformance and consistency in one traversal, preserving the existing check order.
    Combined,
    /// Checks and coerces supplied values, including primary-key integrity.
    /// Defers ordinary requiredness, list bounds, additional uniqueness, and replacement conflicts.
    Conformance,
    /// Check merged inputs that already passed conformance, without rebuilding them.
    Consistency,
}

pub(crate) struct Validator<'context, 'store> {
    context: &'context mut Context,
    schema_store: &'store Store,
    pass: ValidationPass,
}

impl<'context, 'store> Validator<'context, 'store> {
    /// Create a walker that runs the selected validation pass.
    ///
    /// Output construction follows the context's coercion setting.
    pub(crate) fn new(
        schema_store: &'store Store,
        context: &'context mut Context,
        pass: ValidationPass,
    ) -> Self {
        Self {
            context,
            schema_store,
            pass,
        }
    }

    /// Walk the value tree rooted at `schema` using the selected rule groups.
    ///
    /// Append diagnostics to the context and return rebuilt data only when coercion output
    /// is enabled. `None` is not a validity indicator; errors are recorded in the context.
    pub(crate) fn validate<V: ValidatableValue>(
        &mut self,
        schema: SchemaView<'store>,
        value: &V,
    ) -> Option<V::Coerced> {
        self.visit(schema, value, &mut ValidationState::default())
    }

    /// Walk an AVD Design root using key resolution prepared from effective selectors.
    pub(crate) fn validate_with_root_key_resolver<V: ValidatableValue>(
        &mut self,
        resolver: &RootKeyResolver<'store, '_>,
        value: &V,
    ) -> Option<V::Coerced> {
        self.visit_dict(
            resolver.schema(),
            value,
            &mut ValidationState::default(),
            Some(resolver),
        )
    }

    /// Exercise traversal with a caller-supplied path and validation mode in unit tests.
    #[cfg(test)]
    pub(crate) fn validate_with_state<V: ValidatableValue>(
        &mut self,
        schema: SchemaView<'store>,
        value: &V,
        state: &mut ValidationState<'_>,
    ) -> Option<V::Coerced> {
        self.visit(schema, value, state)
    }

    /// Dispatch the current node to its schema-type visitor without changing its path or mode.
    fn visit<V: ValidatableValue>(
        &mut self,
        schema: SchemaView<'store>,
        value: &V,
        state: &mut ValidationState<'_>,
    ) -> Option<V::Coerced> {
        if matches!(self.pass, ValidationPass::Consistency) {
            let scalar_type = match schema {
                SchemaView::Bool(_) => Some(Type::Bool),
                SchemaView::Int(_) => Some(Type::Int),
                SchemaView::Str(_) => Some(Type::Str),
                _ => None,
            };
            if let Some(expected) = scalar_type {
                return if value.is_null() {
                    self.visit_null(schema.required(), value, state, expected)
                } else {
                    None
                };
            }
        }
        match schema {
            SchemaView::Bool(schema) => self.visit_bool(schema, value, state),
            SchemaView::Int(schema) => self.visit_int(schema, value, state),
            SchemaView::Str(schema) => self.visit_str(schema, value, state),
            SchemaView::List(schema) => self.visit_list(schema, value, state),
            SchemaView::Dict(schema) => self.visit_dict(schema, value, state, None),
            SchemaView::AvdDesignRoot(schema) => self.visit_dict(schema, value, state, None),
        }
    }

    /// Check required-null consistency before optionally preserving an accepted null.
    fn visit_null<V: ValidatableValue>(
        &mut self,
        required: bool,
        value: &V,
        state: &ValidationState<'_>,
        expected: Type,
    ) -> Option<V::Coerced> {
        if !matches!(self.pass, ValidationPass::Conformance)
            && consistency::validate_required_null(value, required, self.context, state, expected)
        {
            None
        } else {
            self.context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_null())
        }
    }

    /// Validate a boolean node and optionally rebuild its accepted scalar or null value.
    fn visit_bool<V: ValidatableValue>(
        &mut self,
        schema: avdschema::BoolView<'_>,
        value: &V,
        state: &mut ValidationState<'_>,
    ) -> Option<V::Coerced> {
        match conformance::validate_bool(schema, value, self.context, state) {
            NodeValidation::Valid(value_) => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_bool(value_)),
            NodeValidation::Null => {
                self.visit_null(schema.common().required(), value, state, Type::Bool)
            }
            NodeValidation::Invalid => None,
        }
    }

    /// Validate an integer node, including coercion and constraints, and optionally rebuild it.
    fn visit_int<V: ValidatableValue>(
        &mut self,
        schema: avdschema::IntView<'_>,
        value: &V,
        state: &mut ValidationState<'_>,
    ) -> Option<V::Coerced> {
        match conformance::validate_int(schema, value, self.context, state) {
            NodeValidation::Valid(value_) => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_int(value_)),
            NodeValidation::Null => {
                self.visit_null(schema.common().required(), value, state, Type::Int)
            }
            NodeValidation::Invalid => None,
        }
    }

    /// Validate a string node, including coercion and normalization, and optionally rebuild it.
    fn visit_str<V: ValidatableValue>(
        &mut self,
        schema: avdschema::StrView<'_>,
        value: &V,
        state: &mut ValidationState<'_>,
    ) -> Option<V::Coerced> {
        match conformance::validate_str(schema, value, self.context, state) {
            NodeValidation::Valid(value_) => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_str(value_)),
            NodeValidation::Null => {
                self.visit_null(schema.common().required(), value, state, Type::Str)
            }
            NodeValidation::Invalid => None,
        }
    }

    /// Validate the list and each item at its indexed path, optionally rebuilding the sequence.
    ///
    /// Container validation handles uniqueness; item checks and recursive visits handle
    /// each value. Rebuilt entries retain the backend's item metadata.
    fn visit_list<V: ValidatableValue>(
        &mut self,
        schema: ListView<'store>,
        value: &V,
        state: &mut ValidationState<'_>,
    ) -> Option<V::Coerced> {
        let sequence = match conformance::validate_list(schema, value, self.context, state) {
            NodeValidation::Valid(sequence) => sequence,
            NodeValidation::Null => {
                return self.visit_null(schema.common().required(), value, state, Type::List);
            }
            NodeValidation::Invalid => return None,
        };
        match self.pass {
            ValidationPass::Combined | ValidationPass::Consistency => {
                consistency::validate_list(schema, value, &sequence, self.context, state);
            }
            ValidationPass::Conformance => {
                conformance::validate_primary_key_uniqueness(
                    schema,
                    &sequence,
                    self.context,
                    state,
                );
            }
        }
        let mut coerced = self
            .context
            .configuration
            .return_coerced_data
            .then(|| Vec::with_capacity(sequence.len()));

        for (index, item) in sequence.iter().enumerate() {
            // A backend may return an owned view. Keep it alive while borrowing its value.
            let item_view = item.value();
            let item_value = item_view.borrow();
            state.path.push(index.to_string());
            if !matches!(self.pass, ValidationPass::Consistency) {
                conformance::validate_list_item(schema, item_value, self.context, state);
            }
            let coerced_item = if let Some(item_schema) = schema.items() {
                self.visit(item_schema, item_value, state)
            } else {
                None
            };
            if let Some(ref mut items) = coerced {
                items.push(
                    item.coerced_item(
                        coerced_item.unwrap_or_else(|| item_value.clone_to_coerced()),
                    ),
                );
            }
            state.path.pop();
        }
        coerced.map(|items| value.coerce_sequence(items))
    }

    /// Validate a dictionary while scoping its declared relaxed-validation mode to its children.
    ///
    /// Visit entries before checking missing required keys to preserve diagnostic order,
    /// then restore the caller's mode and optionally rebuild the backend mapping.
    fn visit_dict<V: ValidatableValue, S: DictionarySchema<'store>>(
        &mut self,
        schema: S,
        value: &V,
        state: &mut ValidationState<'_>,
        prepared_resolver: Option<&RootKeyResolver<'store, '_>>,
    ) -> Option<V::Coerced> {
        let node = if matches!(self.pass, ValidationPass::Consistency) {
            value.as_mapping().map_or_else(
                || conformance::invalid_type(value, self.context, state, Type::Dict),
                NodeValidation::Valid,
            )
        } else {
            conformance::validate_dict(schema.dict(), value, self.context, state)
        };
        let mapping = match node {
            NodeValidation::Valid(mapping) => mapping,
            NodeValidation::Null => {
                return self.visit_null(
                    schema.dict().common().required(),
                    value,
                    state,
                    Type::Dict,
                );
            }
            NodeValidation::Invalid => return None,
        };
        // Relaxed validation only applies to the children of the node that declares it.
        let previous_relaxed_validation = state.relaxed_validation;
        if schema.dict().begin_relaxed_validation() {
            state.relaxed_validation = true;
        }
        let coerced_items = self.visit_mapping(schema, &mapping, state, prepared_resolver);
        if !matches!(self.pass, ValidationPass::Conformance) {
            consistency::validate_dict(schema.dict(), value, &mapping, self.context, state);
        }
        state.relaxed_validation = previous_relaxed_validation;

        coerced_items.map(|items| value.coerce_mapping(items))
    }

    // Preserve entries without schema validation, unless root output pruning applies.
    fn coerce_untyped_mapping<'data, M: crate::validatable::ValidatableMapping<'data>>(
        input: &M,
        return_coerced_data: bool,
        omit_unknown: bool,
    ) -> Option<Vec<<M::Value as ValidatableValue>::CoercedMappingItem>> {
        return_coerced_data.then(|| {
            let mut coerced_items = Vec::new();
            if !omit_unknown {
                for pair in input.iter() {
                    coerced_items.push(pair.coerced_item(pair.value().borrow().clone_to_coerced()));
                }
            }
            coerced_items
        })
    }

    /// Visit mapping entries with static-key precedence and resolved AVD root keys.
    ///
    /// Custom values use relaxed validation. Rebuilt entries retain their keys and metadata.
    fn visit_mapping<
        'data,
        M: crate::validatable::ValidatableMapping<'data>,
        S: DictionarySchema<'store>,
    >(
        &mut self,
        schema: S,
        input: &M,
        state: &mut ValidationState<'_>,
        prepared_resolver: Option<&RootKeyResolver<'store, '_>>,
    ) -> Option<Vec<<M::Value as ValidatableValue>::CoercedMappingItem>> {
        let configuration = &self.context.configuration;
        let mut coerced_items = configuration.return_coerced_data.then(Vec::new);
        let omit_unknown = state.path.is_empty() && configuration.omit_unknown_keys_on_root_dict;
        if !schema.has_schema_keys() {
            return Self::coerce_untyped_mapping(
                input,
                configuration.return_coerced_data,
                omit_unknown,
            );
        }

        let check_conformance = !matches!(self.pass, ValidationPass::Consistency);
        let eos_config_schema = if check_conformance
            && state.path.is_empty()
            && configuration.warn_eos_config_keys
            && let Some(SchemaView::Dict(eos_config_schema)) =
                self.schema_store.get(avdschema::SchemaName::EosConfig)
        {
            Some(eos_config_schema)
        } else {
            None
        };
        // Keep caller overrides available while recursive validation borrows the context.
        let overrides = (prepared_resolver.is_none() && state.path.is_empty())
            .then(|| configuration.dynamic_key_overrides.clone())
            .flatten();
        let mut root_key_resolver = None;
        for pair in input.iter() {
            let display_key = pair.display_key();
            let schema_key = pair.schema_key();
            let path_key = schema_key.as_deref().unwrap_or(&display_key);
            let input_value_view = pair.value();
            let input_value = input_value_view.borrow();
            let key_span = pair.key_span();
            let key_source = pair.key_source();
            state.path.push(path_key.to_owned());

            let resolution = if let Some(key) = schema_key.as_deref() {
                schema.resolve_key(
                    key,
                    input,
                    overrides.as_deref(),
                    prepared_resolver,
                    &mut root_key_resolver,
                    &mut self.context.result.resolved_root_keys,
                )
            } else if schema.dict().allow_other_keys() {
                Some(KeyResolution::Allowed)
            } else {
                Some(KeyResolution::Invalid)
            };
            let omit_key = omit_unknown && (schema_key.is_none() || resolution.is_none());
            let coerced_value = match resolution {
                Some(KeyResolution::Schema(key_schema)) => self.visit_key(
                    key_schema,
                    input_value,
                    input,
                    state,
                    (key_span, key_source),
                ),
                Some(KeyResolution::CustomSchema {
                    schema: key_schema,
                    prefix_length,
                    ..
                }) => self.visit_custom_key(
                    key_schema,
                    input_value,
                    input,
                    state,
                    (key_span, key_source),
                    path_key.get(..prefix_length).unwrap_or_default(),
                ),
                unresolved => {
                    if check_conformance {
                        self.report_unresolved_key(
                            unresolved,
                            schema.dict(),
                            state,
                            path_key,
                            (key_span, key_source),
                            eos_config_schema,
                        );
                    }
                    None
                }
            };
            if let Some(ref mut items) = coerced_items
                && !omit_key
            {
                let coerced_value = coerced_value.unwrap_or_else(|| input_value.clone_to_coerced());
                items.push(pair.coerced_item(coerced_value));
            }
            state.path.pop();
        }
        coerced_items
    }

    /// Apply the dictionary's unknown-key policy during conformance.
    fn report_unresolved_key(
        &mut self,
        resolution: Option<KeyResolution<'store>>,
        schema: DictView<'store>,
        state: &ValidationState<'_>,
        key: &str,
        location: (Option<crate::feedback::SourceSpan>, Option<&str>),
        eos_config_schema: Option<DictView<'store>>,
    ) {
        if resolution.is_none() {
            conformance::validate_unknown_key(
                schema,
                state,
                key,
                location,
                eos_config_schema,
                self.context,
            );
        } else if matches!(resolution, Some(KeyResolution::Invalid))
            || matches!(resolution, Some(KeyResolution::UnknownCustomKey))
                && self
                    .context
                    .configuration
                    .prevent_unknown_custom_structured_config_keys
        {
            self.context.add_error_with_span(
                state,
                location.0,
                location.1,
                Violation::UnexpectedKey(),
            );
        }
    }

    /// Check a resolved key's deprecation before recursively validating its value.
    ///
    /// The caller has already pushed the original key onto the path. A removed-key error
    /// stops value traversal; warnings and coexistence errors allow other checks to continue.
    fn visit_key<'data, M: crate::validatable::ValidatableMapping<'data>>(
        &mut self,
        schema: SchemaView<'store>,
        value: &M::Value,
        input: &M,
        state: &mut ValidationState<'_>,
        key_location: (Option<crate::feedback::SourceSpan>, Option<&str>),
    ) -> Option<<M::Value as ValidatableValue>::Coerced> {
        let (key_span, key_source) = key_location;
        match self.check_key_deprecation(schema, key_span.as_ref(), key_source, input, state) {
            ControlFlow::Continue(()) => self.visit(schema, value, state),
            ControlFlow::Break(()) => None,
        }
    }

    /// Check lifecycle during conformance and replacement conflicts during consistency.
    /// Break when a removed-key error requires skipping value validation.
    fn check_key_deprecation<'data, M: crate::validatable::ValidatableMapping<'data>>(
        &mut self,
        schema: SchemaView<'store>,
        key_span: Option<&crate::feedback::SourceSpan>,
        key_source: Option<&str>,
        input: &M,
        state: &ValidationState<'_>,
    ) -> ControlFlow<()> {
        let Some(deprecation) = schema.deprecation() else {
            return ControlFlow::Continue(());
        };
        if !matches!(self.pass, ValidationPass::Consistency) {
            conformance::validate_deprecation(
                deprecation,
                key_span.cloned(),
                key_source,
                self.context,
                state,
            )?;
        }
        if !matches!(self.pass, ValidationPass::Conformance) {
            consistency::validate_deprecation(
                deprecation,
                key_span,
                key_source,
                input,
                self.context,
                state,
            );
        }
        ControlFlow::Continue(())
    }

    /// Validate a custom key with relaxed validation and its prefix in replacement suggestions.
    ///
    /// The prefix applies to this key's deprecation check, not its children.
    /// The caller's path and validation mode are preserved.
    // Keep the scoped custom state out of the ordinary dictionary walker's stack frame.
    #[inline(never)]
    fn visit_custom_key<'data, M: crate::validatable::ValidatableMapping<'data>>(
        &mut self,
        schema: SchemaView<'store>,
        value: &M::Value,
        input: &M,
        state: &mut ValidationState<'_>,
        key_location: (Option<crate::feedback::SourceSpan>, Option<&str>),
        prefix: &str,
    ) -> Option<<M::Value as ValidatableValue>::Coerced> {
        let mut custom_state = ValidationState {
            relaxed_validation: true,
            path: std::mem::take(&mut state.path),
            key_prefix: Some(prefix),
        };
        let (key_span, key_source) = key_location;
        let deprecation_flow =
            self.check_key_deprecation(schema, key_span.as_ref(), key_source, input, &custom_state);
        // Nested replacement names are relative to their already-prefixed parent path.
        custom_state.key_prefix = None;
        let coerced = match deprecation_flow {
            ControlFlow::Continue(()) => self.visit(schema, value, &mut custom_state),
            ControlFlow::Break(()) => None,
        };
        state.path = custom_state.path;
        coerced
    }
}
