// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

pub(crate) mod boolean;
pub(crate) mod conformance;
pub(crate) mod consistency;
pub(crate) mod dict;
pub(crate) mod int;
pub(crate) mod list;
pub(crate) mod store;
pub(crate) mod str;

/// Outcome of validating one node without recursively validating its children.
///
/// Container validators use this to separate node validation from traversal:
/// a caller may traverse [`Valid`](Self::Valid), preserve an accepted
/// [`Null`](Self::Null), or stop after [`Invalid`](Self::Invalid). Validation
/// diagnostics are added to the context before `Invalid` is returned.
///
/// `Valid` only supplies a usable node view: scalar or collection diagnostics may
/// already contain errors, and children and consistency rules may not have run.
/// Neither this outcome nor coerced output proves stage completion.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum NodeValidation<T> {
    /// The node has the expected type and may be traversed through this view.
    Valid(T),
    /// Null passes conformance policy; consistency must still check ordinary requiredness.
    Null,
    /// The node is invalid and the relevant diagnostic has already been added.
    Invalid,
}

#[cfg(test)]
pub(crate) mod test_utils;

#[cfg(test)]
mod staged_tests;
