// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.
use std::sync::Arc;

use avdschema::dict::DynamicKeyOverrides;

use crate::feedback::CoercionNote;
use crate::feedback::ErrorIssue;
use crate::feedback::Feedback;
use crate::feedback::InfoIssue;
use crate::feedback::Path;
use crate::feedback::SourceLocation;
use crate::feedback::SourceSpan;
use crate::feedback::StringLoweredNote;
use crate::feedback::Value;
use crate::feedback::Violation;
use crate::feedback::WarningIssue;
use crate::validatable::ValidatableValue;

/// Configuration and accumulated diagnostics for one validation.
#[derive(Debug)]
pub(crate) struct Context {
    pub configuration: Configuration,
    pub result: ValidationResult,
}

impl Context {
    pub(crate) fn new(configuration: Option<&Configuration>) -> Self {
        Self {
            configuration: configuration.cloned().unwrap_or_default(),
            result: ValidationResult::default(),
        }
    }
    pub(crate) fn add_error_for<V: ValidatableValue>(
        &mut self,
        state: &ValidationState<'_>,
        value: &V,
        error: impl Into<ErrorIssue>,
    ) {
        self.result.errors.push(Feedback {
            path: state.path.clone(),
            span: value.source_span(),
            source: value.source().map(ToString::to_string),
            contributing_locations: value
                .contributing_locations()
                .map(|locations| locations.as_ref().clone())
                .unwrap_or_default(),
            issue: error.into(),
        });
    }

    pub(crate) fn add_error_with_span(
        &mut self,
        state: &ValidationState<'_>,
        span: Option<SourceSpan>,
        source: Option<&str>,
        error: impl Into<ErrorIssue>,
    ) {
        self.result.errors.push(Feedback {
            contributing_locations: Vec::new(),
            path: state.path.clone(),
            span,
            source: source.map(str::to_owned),
            issue: error.into(),
        });
    }

    pub(crate) fn add_warning_with_span(
        &mut self,
        state: &ValidationState<'_>,
        span: Option<SourceSpan>,
        source: Option<&str>,
        warning: impl Into<WarningIssue>,
    ) {
        self.result.warnings.push(Feedback {
            contributing_locations: Vec::new(),
            path: state.path.clone(),
            span,
            source: source.map(str::to_owned),
            issue: warning.into(),
        });
    }

    pub(crate) fn add_info_for<V: ValidatableValue>(
        &mut self,
        state: &ValidationState<'_>,
        value: &V,
        info: impl Into<InfoIssue>,
    ) {
        self.result.infos.push(Feedback {
            contributing_locations: value
                .contributing_locations()
                .map(|locations| locations.as_ref().clone())
                .unwrap_or_default(),
            path: state.path.clone(),
            span: value.source_span(),
            source: value.source().map(ToString::to_string),
            issue: info.into(),
        });
    }

    pub(crate) fn add_coercion_for<V: ValidatableValue>(
        &mut self,
        state: &ValidationState<'_>,
        value: &V,
        made: impl Into<Value>,
    ) {
        if self.configuration.return_coercion_infos {
            self.add_info_for(
                state,
                value,
                CoercionNote {
                    found: value.to_feedback_value(),
                    made: made.into(),
                },
            );
        }
    }

    pub(crate) fn add_string_lowered_for<V: ValidatableValue>(
        &mut self,
        state: &ValidationState<'_>,
        value: &V,
        found: &str,
        made: &str,
    ) {
        if self.configuration.return_coercion_infos {
            self.add_info_for(
                state,
                value,
                StringLoweredNote {
                    found: found.to_owned(),
                    made: made.to_owned(),
                },
            );
        }
    }

    pub(crate) fn add_duplicate_value_violation_pair(
        &mut self,
        state: &ValidationState<'_>,
        location_a: &ValueLocation,
        location_b: &ValueLocation,
    ) {
        for (location, other) in [(location_a, location_b), (location_b, location_a)] {
            self.result.errors.push(Feedback {
                contributing_locations: location
                    .contributing_locations
                    .as_deref()
                    .cloned()
                    .unwrap_or_default(),
                path: state.path.clone_with_slice(&location.trail),
                span: location.span.clone(),
                source: location.source.as_deref().map(str::to_owned),
                issue: Violation::ValueNotUnique {
                    other_path: state.path.clone_with_slice(&other.trail),
                    other_span: other.span.clone(),
                    other_source: other.source.as_deref().map(str::to_owned),
                }
                .into(),
            });
        }
    }
}

/// Relative diagnostic location retained after a temporary value view is dropped.
#[derive(Debug)]
pub(crate) struct ValueLocation {
    trail: Vec<String>,
    span: Option<SourceSpan>,
    source: Option<Arc<str>>,
    contributing_locations: Option<Arc<Vec<SourceLocation>>>,
}

impl ValueLocation {
    pub(crate) fn new<V: ValidatableValue>(trail: Vec<String>, value: &V) -> Self {
        Self {
            trail,
            span: value.source_span(),
            source: value.source().cloned(),
            contributing_locations: value.contributing_locations().cloned(),
        }
    }
}

/// Short-lived traversal state passed alongside [`Context`] during validation.
///
/// Context owns configuration and the accumulated result. This state carries
/// only the location and mode of the node currently being validated.
#[derive(Clone, Debug, Default)]
pub(crate) struct ValidationState<'prefix> {
    /// Suppress ordinary requiredness and deprecated/replacement coexistence checks.
    /// This flag does not switch between conformance and consistency validation.
    /// Used for `structured_config` and custom structured configuration values.
    pub(crate) relaxed_validation: bool,
    pub(crate) path: Path,
    /// Matched custom prefix for replacement suggestions on the current key only.
    /// Borrowed from the input key and cleared before visiting its children.
    pub(crate) key_prefix: Option<&'prefix str>,
}

#[cfg(test)]
impl ValidationState<'_> {
    pub(crate) fn with_path(path: Path) -> Self {
        Self {
            path,
            ..Default::default()
        }
    }
}

/// Configuration to use during validation.
#[derive(Clone, Debug, Default)]
pub struct Configuration {
    /// Optional caller-supplied dynamic key overrides keyed by concrete input key.
    /// The override value identifies the source whose schema should be used for that key.
    /// This is used by the LSP when interpreting # comments on keys.
    /// Stored behind Arc so cloning Configuration for each new Context stays cheap.
    pub dynamic_key_overrides: Option<Arc<DynamicKeyOverrides>>,
    pub ignore_required_keys_on_root_dict: bool,
    /// Omit unmatched keys from the root dictionary in coerced output (default: false).
    /// Static, dynamic, and custom-prefix keys resolved by the schema are retained.
    /// Nested dictionaries and validation diagnostics are unchanged.
    pub omit_unknown_keys_on_root_dict: bool,
    /// Reject prefixed AVD Design keys without a matching EOS Config key.
    /// Underscore-prefixed custom variables remain allowed. Defaults to false.
    pub prevent_unknown_custom_structured_config_keys: bool,
    /// By default Null/None values are ignored on optional fields no matter which data type is expected.
    /// Setting this will instead emit type errors for Null values.
    pub restrict_null_values: bool,
    /// When true, validation returns coerced data with types adjusted according to the schema.
    /// When false (default), validation returns a null placeholder to avoid expensive cloning.
    pub return_coerced_data: bool,
    /// Set to true when you need the coerced output (e.g., for data transformation).
    /// Set to false for validation-only use cases (e.g., LSP diagnostics).
    pub return_coercion_infos: bool,
    /// When validating `avd_design`, emit warnings for top-level keys that exist in `eos_config`
    /// but not in `avd_design`.
    pub warn_eos_config_keys: bool,
}

#[derive(Clone, Debug, Default)]
pub struct ValidationResult {
    pub errors: Vec<Feedback<ErrorIssue>>,
    pub warnings: Vec<Feedback<WarningIssue>>,
    pub infos: Vec<Feedback<InfoIssue>>,
    /// Non-static input keys and the schema identifiers used to validate them.
    ///
    /// Absent and static keys are excluded. Present values may be null or invalid;
    /// errors must still be checked.
    /// Reuse it only with the same schema store and root that produced this result.
    pub resolved_root_keys: avdschema::ResolvedRootKeys,
}
