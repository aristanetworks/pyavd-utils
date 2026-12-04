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
    fn resolve_non_static_key<'data, M: crate::validatable::ValidatableMapping<'data>>(
        self,
        key: &str,
        input: &M,
        overrides: Option<&DynamicKeyOverrides>,
        resolved: &mut Option<ResolvedKeys<'store>>,
    ) -> Option<SchemaView<'store>>;
}

impl<'store> DictionarySchema<'store> for DictView<'store> {
    fn dict(self) -> DictView<'store> {
        self
    }
    fn has_schema_keys(self) -> bool {
        self.has_schema_keys()
    }
    fn resolve_non_static_key<'data, M: crate::validatable::ValidatableMapping<'data>>(
        self,
        _key: &str,
        _input: &M,
        _overrides: Option<&DynamicKeyOverrides>,
        _resolved: &mut Option<ResolvedKeys<'store>>,
    ) -> Option<SchemaView<'store>> {
        None
    }
}

impl<'store> DictionarySchema<'store> for AvdDesignRootView<'store> {
    fn dict(self) -> DictView<'store> {
        self.dict()
    }
    fn has_schema_keys(self) -> bool {
        self.has_schema_keys()
    }
    fn resolve_non_static_key<'data, M: crate::validatable::ValidatableMapping<'data>>(
        self,
        key: &str,
        input: &M,
        overrides: Option<&DynamicKeyOverrides>,
        resolved: &mut Option<ResolvedKeys<'store>>,
    ) -> Option<SchemaView<'store>> {
        resolved
            .get_or_insert_with(|| {
                let input = input.as_schema_data_mapping();
                self.resolve_keys(input, overrides)
            })
            .get(key)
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
        state: &mut ValidationState,
    ) -> Option<V::Coerced> {
        self.visit(schema, value, state)
    }

    /// Dispatch the current node to its schema-type visitor without changing its path or mode.
    fn visit<V: ValidatableValue>(
        &mut self,
        schema: SchemaView<'store>,
        value: &V,
        state: &mut ValidationState,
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
        state: &mut ValidationState,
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
        state: &mut ValidationState,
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
        state: &mut ValidationState,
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
        state: &mut ValidationState,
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
        state: &mut ValidationState,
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

    /// Visit mapping entries with static-key precedence and lazy data-dependent resolution.
    ///
    /// The first static lookup miss at the AVD Design root resolves its dynamic names.
    /// Unknown keys follow the dictionary's policy.
    /// Rebuilt entries retain their original keys and backend metadata.
    fn visit_mapping<
        'data,
        M: crate::validatable::ValidatableMapping<'data>,
        S: DictionarySchema<'store>,
    >(
        &mut self,
        schema: S,
        input: &M,
        state: &mut ValidationState,
    ) -> Option<Vec<<M::Value as ValidatableValue>::CoercedMappingItem>> {
        let mut coerced_items = self
            .context
            .configuration
            .return_coerced_data
            .then(Vec::new);

        if !schema.has_schema_keys() {
            if let Some(ref mut items) = coerced_items {
                for pair in input.iter() {
                    items.push(pair.coerced_item(pair.value().borrow().clone_to_coerced()));
                }
            }
            return coerced_items;
        }

        let eos_config_schema = self.eos_config_schema_for_mapping(state);
        let resolved_root_keys = self
            .resolve_mapping_root_keys(schema, input)
            .inspect_err(|error| self.record_dynamic_key_error(state, error))
            .ok()?;
        for pair in input.iter() {
            let display_key = pair.display_key();
            let schema_key = pair.schema_key();
            let path_key = schema_key.as_deref().unwrap_or(&display_key);
            let input_value_view = pair.value();
            let input_value = input_value_view.borrow();
            let key_span = pair.key_span();
            let key_source = pair.key_source();
            state.path.push(path_key.to_owned());

            let coerced_value = if let Some(key) = schema_key.as_deref() {
                let key_schema = schema.dict().key(key).or_else(|| {
                    schema.resolve_non_static_key(
                        key,
                        input,
                        self.context.configuration.dynamic_key_overrides.as_deref(),
                        &mut resolved_keys,
                    )
                });
                if let Some(key_schema) = key_schema {
                    self.visit_key(
                        key_schema,
                        input_value,
                        input,
                        state,
                        (key_span, key_source),
                    )
                } else {
                    self.report_unknown_key(
                        schema.dict(),
                        state,
                        path_key,
                        (key_span, key_source),
                        eos_config_schema,
                    );
                    None
                }
            } else {
                if !schema.dict().allow_other_keys() {
                    self.context.add_error_with_span(
                        state,
                        key_span,
                        key_source,
                        Violation::UnexpectedKey(),
                    );
                }
                if let Some(ref mut items) = coerced_items {
                    items.push(pair.coerced_item(input_value.clone_to_coerced()));
                }
                state.path.pop();
                continue;
            };

            let key_schema = if let Some(key_schema) = schema.key(input_schema_key) {
                Some(key_schema)
            } else if let Some(key_schema) = resolved_root_keys
                .as_ref()
                .and_then(|keys| keys.get(input_schema_key))
                .and_then(|resolved| self.schema_store.schema(resolved.schema_id))
            {
                Some(key_schema)
            } else if input_schema_key.starts_with('_') {
                None
            } else {
                if !schema.allow_other_keys() {
                    self.context.add_error_with_span(
                        state,
                        key_span.clone(),
                        key_source,
                        Violation::UnexpectedKey(),
                    );
                } else if let Some(eos_config_schema) = eos_config_schema
                    && eos_config_schema.key(input_schema_key).is_some()
                    && !EOS_CLI_CONFIG_GEN_ROLE_KEYS.contains(&input_schema_key)
                {
                    self.context.add_warning_with_span(
                        state,
                        key_span.clone(),
                        key_source,
                        IgnoredEosConfigKey {},
                    );
                }
                None
            };

            if let Some(ref mut items) = coerced_items {
                let coerced_value = coerced_value.unwrap_or_else(|| input_value.clone_to_coerced());
                items.push(pair.coerced_item(coerced_value));
            }
            state.path.pop();
        }
        self.record_root_keys(schema, resolved_root_keys, state);
        coerced_items
    }

    /// Skip dynamic resolution for static dictionaries, including their nested children.
    fn resolve_mapping_root_keys<'data, M: crate::validatable::ValidatableMapping<'data>>(
        &self,
        schema: DictView<'store>,
        input: &M,
    ) -> Result<Option<avdschema::ResolvedRootKeys>, avdschema::UnsupportedDynamicKeySource> {
        if !schema.has_dynamic_keys() {
            return Ok(None);
        }
        avdschema::resolve_root_keys(
            schema,
            input.as_schema_data_mapping(),
            self.context.configuration.dynamic_key_overrides.as_deref(),
        )
        .map(Some)
    }

    /// Select the schema used to warn about ignored EOS Config keys at the root.
    fn eos_config_schema_for_mapping(&self, state: &ValidationState) -> Option<DictView<'store>> {
        if state.path.is_empty()
            && self.context.configuration.warn_eos_config_keys
            && let Some(SchemaView::Dict(schema)) = self.schema_store.get("eos_config")
        {
            Some(schema)
        } else {
            None
        } else {
            self.visit(schema, value, state)
        }
    }

    /// Record a dynamic-key source error without attributing it to an input location.
    fn record_dynamic_key_error(
        &mut self,
        state: &ValidationState,
        error: &avdschema::UnsupportedDynamicKeySource,
    ) {
        self.context.add_error_with_span(
            state,
            None,
            None,
            crate::feedback::ErrorIssue::InternalError {
                message: error.to_string(),
            },
        );
    }

    /// Retain root schema selections after visiting children, without borrowing their input.
    /// Nested dictionaries must not replace the document's root selections.
    fn record_root_keys(
        &mut self,
        schema: DictView<'store>,
        resolved_root_keys: Option<avdschema::ResolvedRootKeys>,
        state: &ValidationState,
        input_key: &str,
        key_location: (Option<crate::feedback::SourceSpan>, Option<&str>),
        eos_config_schema: Option<DictView<'store>>,
    ) {
        if state.path.is_empty()
            && let Some(mut resolved_root_keys) = resolved_root_keys
        {
            resolved_root_keys.retain(|key, _| schema.key(key).is_none());
            self.context.result.resolved_root_keys = resolved_root_keys;
        }
    }
}
