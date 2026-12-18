// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Rules for interpreting supplied, potentially incomplete data.
//!
//! Structure, duplicate mapping keys, coercion, scalar constraints, explicit null
//! policy, lifecycle diagnostics, and primary-key integrity belong here. Identity
//! checks are separate hooks so the combined walker can retain its existing order.
//! Primary-key uniqueness uses [`super::list::validate_primary_key_uniqueness`],
//! shared with consistency. Key admission and schema selection remain at the
//! walker's key-resolution points.
//!
//! These are node/edge checks, not a checked-value API.
//! Callers must run all applicable checks and inspect diagnostics before treating
//! data as conforming; `NodeValidation::Valid` alone is insufficient.

use super::NodeValidation;
pub(crate) use super::boolean::validate_conformance as validate_bool;
pub(crate) use super::dict::validate_conformance as validate_dict;
pub(crate) use super::dict::validate_deprecation_conformance as validate_deprecation;
pub(crate) use super::dict::validate_unknown_key;
pub(crate) use super::int::validate_conformance as validate_int;
pub(crate) use super::list::validate_conformance as validate_list;
pub(crate) use super::list::validate_item_conformance as validate_list_item;
pub(crate) use super::list::validate_primary_key_uniqueness;
pub(crate) use super::str::validate_conformance as validate_str;
use crate::context::Context;
use crate::context::ValidationState;
use crate::feedback::Type;
use crate::feedback::Violation;
use crate::validatable::ValidatableValue;

/// Reject invalid types and explicitly restricted nulls, deferring ordinary requiredness.
pub(crate) fn invalid_type<T, V: ValidatableValue>(
    value: &V,
    ctx: &mut Context,
    state: &ValidationState<'_>,
    expected: Type,
) -> NodeValidation<T> {
    if value.is_null() && !ctx.configuration.restrict_null_values {
        NodeValidation::Null
    } else {
        ctx.add_error_for(
            state,
            value,
            Violation::InvalidType {
                expected,
                found: value.value_type(),
            },
        );
        NodeValidation::Invalid
    }
}
