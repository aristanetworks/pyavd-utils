// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Rules requiring complete, resolved, conforming data.
//!
//! Ordinary requiredness (including required nulls), list bounds, all collection
//! uniqueness, and deprecated/replacement coexistence belong here. These checks
//! borrow input without coercing, normalizing, rebuilding it, or rechecking scalars.
//! Primary-key uniqueness shares the conformance implementation.
//!
//! The existing combined walker invokes these checks at their historical points,
//! interleaved with conformance in one traversal. It compares integer primary keys
//! by their coerced values and uses the input values for other uniqueness checks.
//! A future standalone consistency traversal must require successful conformance
//! under compatible schema/context/policy and run the full enabled rule set.
//! Relaxed validation is a requiredness/coexistence policy, not a stage selector;
//! neither a partial set of checks nor coerced output proves consistency completion.

pub(crate) use super::dict::validate_consistency as validate_dict;
pub(crate) use super::dict::validate_deprecation_consistency as validate_deprecation;
pub(crate) use super::list::validate_consistency as validate_list;
use crate::context::Context;
use crate::context::ValidationState;
use crate::feedback::Type;
use crate::feedback::Violation;
use crate::validatable::ValidatableValue;

/// Reject an otherwise accepted null solely because of ordinary requiredness.
///
/// Called only after conformance accepts null, so explicit null restrictions have
/// already been checked. Return whether a required-null error was recorded.
pub(crate) fn validate_required_null<V: ValidatableValue>(
    value: &V,
    required: bool,
    ctx: &mut Context,
    state: &ValidationState<'_>,
    expected: Type,
) -> bool {
    let enforce_required = required
        && !state.relaxed_validation
        && !(ctx.configuration.ignore_required_keys_on_root_dict && state.path.len() == 1);
    if enforce_required {
        ctx.add_error_for(
            state,
            value,
            Violation::InvalidType {
                expected,
                found: Type::Null,
            },
        );
    }
    enforce_required
}
