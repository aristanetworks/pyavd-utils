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

use avdschema::AvdDesignRootView;
use avdschema::DictView;
use avdschema::DynamicKeyOverrides;
use avdschema::KeyResolution;
use avdschema::ListView;
use avdschema::ResolvedKeys;
use avdschema::SchemaView;
use avdschema::Store;

use crate::context::Context;
use crate::context::ValidationState;
use crate::feedback::IgnoredEosConfigKey;
use crate::feedback::Violation;
use crate::validatable::ValidatableMappingPair as _;
use crate::validatable::ValidatableSequence as _;
use crate::validatable::ValidatableSequenceItem as _;
use crate::validatable::ValidatableValue;
use crate::validation::NodeValidation;
use crate::validation::boolean;
use crate::validation::dict;
use crate::validation::int;
use crate::validation::list;
use crate::validation::str;

// This must be kept up to date when adding role keys in eos_config schema.
// TODO: Eventually this will go away as we stop warning.
const EOS_CLI_CONFIG_GEN_ROLE_KEYS: [&str; 8] = [
    "avd_structured_config_file_format",
    "custom_templates",
    "eos_cli_config_gen_configuration",
    "eos_cli_config_gen_documentation",
    "eos_cli_config_gen_keep_tmp_files",
    "eos_cli_config_gen_tmp_dir",
    "eos_cli_config_gen_validate_inputs_batch_size",
    "read_structured_config_from_file",
];

/// Dictionary behavior shared by ordinary schemas and the AVD Design root.
trait DictionarySchema<'store>: Copy {
    fn dict(self) -> DictView<'store>;
    fn has_schema_keys(self) -> bool;
    fn resolve_key<'names, 'data: 'names, M: crate::validatable::ValidatableMapping<'data>>(
        self,
        key: &str,
        _input: &'names M,
        _overrides: Option<&'names DynamicKeyOverrides>,
        _resolved: &mut Option<ResolvedKeys<'store, 'names>>,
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
        resolved: &mut Option<ResolvedKeys<'store, 'names>>,
    ) -> Option<KeyResolution<'store>>
    where
        'store: 'names,
    {
        self.dict().key(key).map(KeyResolution::Schema).or_else(|| {
            let input = input.as_schema_data_mapping();
            resolved
                .get_or_insert_with(|| self.resolve_keys(input, overrides))
                .select_non_static(key)
        })
    }
}

pub(crate) struct Validator<'context, 'store> {
    context: &'context mut Context,
    schema_store: &'store Store,
}

impl<'context, 'store> Validator<'context, 'store> {
    /// Bind a walker to the schema store and validation context.
    pub(crate) fn new(schema_store: &'store Store, context: &'context mut Context) -> Self {
        Self {
            context,
            schema_store,
        }
    }

    /// Validate the complete value tree rooted at `schema`, starting with an empty path.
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
        match schema {
            SchemaView::Bool(schema) => self.visit_bool(schema, value, state),
            SchemaView::Int(schema) => self.visit_int(schema, value, state),
            SchemaView::Str(schema) => self.visit_str(schema, value, state),
            SchemaView::List(schema) => self.visit_list(schema, value, state),
            SchemaView::Dict(schema) => self.visit_dict(schema, value, state),
            SchemaView::AvdDesignRoot(schema) => self.visit_dict(schema, value, state),
        }
    }

    /// Validate a boolean node and optionally rebuild its accepted scalar or null value.
    fn visit_bool<V: ValidatableValue>(
        &mut self,
        schema: avdschema::BoolView<'_>,
        value: &V,
        state: &mut ValidationState<'_>,
    ) -> Option<V::Coerced> {
        match boolean::validate_node(schema, value, self.context, state) {
            NodeValidation::Valid(value_) => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_bool(value_)),
            NodeValidation::Null => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_null()),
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
        match int::validate_node(schema, value, self.context, state) {
            NodeValidation::Valid(value_) => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_int(value_)),
            NodeValidation::Null => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_null()),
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
        match str::validate_node(schema, value, self.context, state) {
            NodeValidation::Valid(value_) => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_str(value_)),
            NodeValidation::Null => self
                .context
                .configuration
                .return_coerced_data
                .then(|| value.coerce_null()),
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
        let sequence = match list::validate_node(schema, value, self.context, state) {
            NodeValidation::Valid(sequence) => sequence,
            NodeValidation::Null => {
                return self
                    .context
                    .configuration
                    .return_coerced_data
                    .then(|| value.coerce_null());
            }
            NodeValidation::Invalid => return None,
        };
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
            list::validate_item_node(schema, item_value, self.context, state);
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
    ) -> Option<V::Coerced> {
        let mapping = match dict::validate_node(schema.dict(), value, self.context, state) {
            NodeValidation::Valid(mapping) => mapping,
            NodeValidation::Null => {
                return self
                    .context
                    .configuration
                    .return_coerced_data
                    .then(|| value.coerce_null());
            }
            NodeValidation::Invalid => return None,
        };
        // Relaxed validation only applies to the children of the node that declares it.
        let previous_relaxed_validation = state.relaxed_validation;
        if schema.dict().begin_relaxed_validation() {
            state.relaxed_validation = true;
        }
        let coerced_items = self.visit_mapping(schema, &mapping, state);
        dict::finish_node_validation(schema.dict(), value, &mapping, self.context, state);
        state.relaxed_validation = previous_relaxed_validation;

        coerced_items.map(|items| value.coerce_mapping(items))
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
    ) -> Option<Vec<<M::Value as ValidatableValue>::CoercedMappingItem>> {
        let configuration = &self.context.configuration;
        let mut coerced_items = configuration.return_coerced_data.then(Vec::new);
        let omit_unknown = state.path.is_empty() && configuration.omit_unknown_keys_on_root_dict;
        if !schema.has_schema_keys() {
            if let Some(ref mut items) = coerced_items
                && !omit_unknown
            {
                for pair in input.iter() {
                    items.push(pair.coerced_item(pair.value().borrow().clone_to_coerced()));
                }
            }
            return coerced_items;
        }

        let eos_config_schema = if state.path.is_empty()
            && configuration.warn_eos_config_keys
            && let Some(SchemaView::Dict(eos_config_schema)) =
                self.schema_store.get(avdschema::SchemaName::EosConfig)
        {
            Some(eos_config_schema)
        } else {
            None
        };
        // Keep caller overrides available while recursive validation borrows the context.
        let overrides = state
            .path
            .is_empty()
            .then(|| configuration.dynamic_key_overrides.clone())
            .flatten();
        let mut resolved_keys = None;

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
                schema.resolve_key(key, input, overrides.as_deref(), &mut resolved_keys)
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
                Some(KeyResolution::Invalid) => {
                    self.context.add_error_with_span(
                        state,
                        key_span,
                        key_source,
                        Violation::UnexpectedKey(),
                    );
                    None
                }
                Some(KeyResolution::Allowed) => None,
                None => {
                    self.report_unknown_key(
                        schema.dict(),
                        state,
                        path_key,
                        (key_span, key_source),
                        eos_config_schema,
                    );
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
        if state.path.is_empty()
            && let Some(keys) = resolved_keys
        {
            self.context.result.resolved_root_keys = keys.into_root_keys();
        }
        coerced_items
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
        if dict::check_deprecation(schema, key_span, key_source, input, self.context, state) {
            None
        } else {
            self.visit(schema, value, state)
        }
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
        let removed = dict::check_deprecation(
            schema,
            key_span,
            key_source,
            input,
            self.context,
            &custom_state,
        );
        // Nested replacement names are relative to their already-prefixed parent path.
        custom_state.key_prefix = None;
        let coerced = if removed {
            None
        } else {
            self.visit(schema, value, &mut custom_state)
        };
        state.path = custom_state.path;
        coerced
    }

    /// Apply unknown-key diagnostics after static, dynamic, and custom resolution have failed.
    ///
    /// Ignore underscore-prefixed keys. Reject other keys when the dictionary disallows
    /// them, or use the optional EOS target to warn about ignored EOS configuration keys,
    /// excluding the recognized role-control keys.
    fn report_unknown_key(
        &mut self,
        schema: DictView<'store>,
        state: &ValidationState<'_>,
        input_key: &str,
        key_location: (Option<crate::feedback::SourceSpan>, Option<&str>),
        eos_config_schema: Option<DictView<'store>>,
    ) {
        if input_key.starts_with('_') {
            return;
        }
        let (key_span, key_source) = key_location;
        if !schema.allow_other_keys() {
            self.context.add_error_with_span(
                state,
                key_span,
                key_source,
                Violation::UnexpectedKey(),
            );
        } else if let Some(eos_config_schema) = eos_config_schema
            && eos_config_schema.key(input_key).is_some()
            && !EOS_CLI_CONFIG_GEN_ROLE_KEYS.contains(&input_key)
        {
            self.context
                .add_warning_with_span(state, key_span, key_source, IgnoredEosConfigKey {});
        }
    }
}
