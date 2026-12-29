// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! Traits for abstracting over different value representations.
//!
//! This module defines traits that allow validation code to work with different
//! structured value representations, enabling reuse of validation logic across
//! parsers and in-memory data models.
//!
//! # Coercion Behavior
//!
//! Some accessor methods perform type coercion to handle YAML's loose typing:
//!
//! - [`as_str()`](ValidatableValue::as_str): Coerces int, float, and bool to string
//! - [`as_i64()`](ValidatableValue::as_i64): Coerces string to int (if parseable)
//! - [`as_bool()`](ValidatableValue::as_bool): No coercion (strict)

mod pyvalue_impl;

use std::borrow::Borrow;
use std::borrow::Cow;
use std::sync::Arc;

use schema_data::SchemaDataMapping;

use crate::feedback::SourceLocation;
use crate::feedback::SourceSpan;
use crate::feedback::Type;

// Attempt lossless conversion to i64.
pub(crate) fn integral_float_to_i64(float: f64) -> Option<i64> {
    if !float.is_finite() || float.fract() != 0.0 {
        return None;
    }

    let value = float as i64;
    // Positive out-of-range floats saturate to i64::MAX, and `i64::MAX as f64`
    // rounds up to 2^63, so the round-trip check below would not reject them.
    if value == i64::MAX && float.is_sign_positive() {
        return None;
    }

    (value as f64 == float).then_some(value)
}

/// A value that can be validated against a schema.
///
/// This trait abstracts over the common operations needed during validation,
/// allowing the same validation logic to work with different value representations.
pub trait ValidatableValue: Sized {
    /// A child value returned by structural access.
    ///
    /// Backends storing children directly can use `&'a Self`. Backends that
    /// synthesize wrappers can return an owned wrapper instead. Call
    /// [`Borrow::borrow`] to access the value while keeping its view alive.
    /// The view itself does not need to implement `ValidatableValue`.
    type View<'a>: Borrow<Self>
    where
        Self: 'a;

    /// The mapping type returned by [`as_mapping`](Self::as_mapping).
    type Mapping<'a>: ValidatableMapping<'a, Value = Self>
    where
        Self: 'a;

    /// The sequence type returned by [`as_sequence`](Self::as_sequence).
    type Sequence<'a>: ValidatableSequence<'a, Value = Self>
    where
        Self: 'a;

    /// The output type after coercion.
    ///
    /// For `serde_json::Value`, this is `Value` (same type).
    type Coerced;

    /// The output entry type used when rebuilding a coerced mapping.
    ///
    /// JSON can use a simple `(String, Value)` pair, while YAML uses its
    /// native mapping-pair type so key and pair spans can be preserved.
    type CoercedMappingItem;

    /// The output item type used when rebuilding a coerced sequence.
    ///
    /// JSON uses a plain value, while YAML retains the sequence-item span
    /// and header comment alongside the coerced node.
    type CoercedSequenceItem;

    // === Strict type checking (no coercion) ===

    /// Returns `true` if this value is null/None.
    fn is_null(&self) -> bool;

    /// Returns `true` if this value is a string type.
    fn is_str(&self) -> bool;

    /// Returns `true` if this value is an integer type.
    fn is_int(&self) -> bool;

    /// Returns `true` if this value is a boolean type.
    fn is_bool(&self) -> bool;

    /// Returns true if this value is a float.
    fn is_float(&self) -> bool;

    // === Value extraction with coercion ===

    /// Try to get this value as a string, coercing if possible.
    ///
    /// Coerces:
    /// - Int → String (e.g., `42` → `"42"`)
    /// - Float → String (e.g., `3.14` → `"3.14"`)
    /// - Bool → String (e.g., `true` → `"True"`)
    ///
    /// Borrows strings and boolean text; formatting numbers may allocate.
    fn as_str(&self) -> Option<Cow<'_, str>>;

    /// Try to get this value as a 64-bit signed integer, coercing if possible.
    ///
    /// Coerces:
    /// - Number → Int (if representable as `i64`; this also
    ///   includes finite integral floats such as `123.0` → `123`)
    /// - String → Int (if parseable, e.g., `"123"` → `123`)
    /// - Bool → Int (`true` → `1`, `false` → `0`)
    fn as_i64(&self) -> Option<i64>;

    /// Try to get this value as a boolean (strict, no coercion).
    fn as_bool(&self) -> Option<bool>;

    // === Structural access ===

    /// Try to get this value as a mapping (object/dict).
    fn as_mapping(&self) -> Option<Self::Mapping<'_>>;

    /// Try to get this value as a sequence (array/list).
    fn as_sequence(&self) -> Option<Self::Sequence<'_>>;

    // === Quick child access ===

    /// Get a child value by key, if this is a mapping.
    ///
    /// This is a convenience method for quick lookups like checking if a
    /// primary key exists. Returns `None` if this is not a mapping or if
    /// the key doesn't exist.
    fn get(&self, key: &str) -> Option<Self::View<'_>>;

    // === Type information for error reporting ===

    /// Get the type of this value for error reporting.
    fn value_type(&self) -> Type;

    /// Convert to `feedback::Value` for use in `CoercionNote`.
    /// This is used to record what value was coerced from.
    fn to_feedback_value(&self) -> crate::feedback::Value;

    /// Get the shared opaque source identifier for this value, if available.
    ///
    /// Clone the handle to retain the identifier without copying its text.
    fn source(&self) -> Option<&Arc<str>> {
        None
    }

    /// Get the source span for this value, if available.
    fn source_span(&self) -> Option<SourceSpan> {
        None
    }

    /// Additional declarations participating in a merged mapping or sequence.
    /// Scalars and unmerged backends return `None`. Clone the shared handle to
    /// retain contributions beyond a temporary value view without copying them.
    /// The primary location is exposed separately by `source` and `source_span`.
    fn contributing_locations(&self) -> Option<&Arc<Vec<SourceLocation>>> {
        None
    }

    // === Path navigation ===

    /// Check if a value exists at the given dot-separated path.
    ///
    /// This is used for checking deprecation conflicts where we need to
    /// verify if a replacement key exists.
    fn path_exists(&self, path: &str) -> bool {
        let mut found = false;
        self.walk_path(path, &mut |_, _| found = true);
        found
    }

    /// Visit every value matching a dot-separated path.
    ///
    /// Path traversal expands through sequences automatically, so a path like
    /// `items.name` matches the `name` key under every item in a list. An empty
    /// path visits the value itself for scalars/mappings, and recursively visits
    /// sequence items for sequences.
    ///
    /// The visitor receives the concrete path (including list indexes) and the
    /// matched value. References are valid only during the call: a backend may
    /// synthesize an owned child view that is dropped after it is visited.
    fn walk_path(&self, path: &str, visitor: &mut impl FnMut(&[String], &Self)) {
        let components: Vec<&str> = if path.is_empty() {
            Vec::new()
        } else {
            path.split('.').collect()
        };
        self.walk(&components, &mut Vec::new(), visitor);
    }

    /// Recursively visit a path while maintaining its concrete trail.
    fn walk(
        &self,
        components: &[&str],
        trail: &mut Vec<String>,
        visitor: &mut impl FnMut(&[String], &Self),
    ) {
        if let Some(seq) = self.as_sequence() {
            for (index, item) in seq.iter().enumerate() {
                trail.push(index.to_string());
                item.value().borrow().walk(components, trail, visitor);
                trail.pop();
            }
            return;
        }

        let Some((component, rest)) = components.split_first() else {
            visitor(trail, self);
            return;
        };

        if let Some(child) = self.get(component) {
            trail.push((*component).to_owned());
            child.borrow().walk(rest, trail, visitor);
            trail.pop();
        }
    }

    // === Coercion builders ===
    //
    // These methods construct coerced output values, preserving metadata
    // (like spans) from the original value.

    /// Create a coerced null value.
    fn coerce_null(&self) -> Self::Coerced;

    /// Create a coerced boolean value.
    fn coerce_bool(&self, value: bool) -> Self::Coerced;

    /// Create a coerced integer value.
    fn coerce_int(&self, value: i64) -> Self::Coerced;

    /// Create a coerced string value.
    ///
    /// Retain borrowed strings until the backend decides whether ownership is needed.
    fn coerce_str(&self, value: Cow<'_, str>) -> Self::Coerced;

    /// Create a coerced sequence from coerced items.
    fn coerce_sequence(&self, items: Vec<Self::CoercedSequenceItem>) -> Self::Coerced;

    /// Create a coerced mapping from coerced key-value pairs.
    fn coerce_mapping(&self, items: Vec<Self::CoercedMappingItem>) -> Self::Coerced;

    /// Clone the value as-is without type coercion.
    /// Used when there's no schema to guide coercion.
    fn clone_to_coerced(&self) -> Self::Coerced;
}

/// A mapping (object/dict) that can be iterated and queried.
pub trait ValidatableMapping<'a> {
    /// The type of values in this mapping.
    type Value: ValidatableValue + 'a;

    /// A view that can be used with avdschema helper functions.
    type SchemaDataMapping<'s>: SchemaDataMapping<'s>
    where
        Self: 's;

    /// The mapping pair type yielded by iteration.
    type Pair: ValidatableMappingPair<'a, Value = <Self as ValidatableMapping<'a>>::Value>;

    /// Iterator type for mapping pairs.
    type Iter: Iterator<Item = Self::Pair>;

    /// Get a value by key.
    fn get(&self, key: &str) -> Option<<Self::Value as ValidatableValue>::View<'a>>;

    /// Return duplicate keys found in this mapping.
    fn duplicate_keys(&self) -> Vec<MappingDuplicateKey<'a>> {
        Vec::new()
    }

    /// Expose this mapping as a schema-data mapping view.
    fn as_schema_data_mapping(&self) -> Self::SchemaDataMapping<'_>;

    /// Check if a key exists in the mapping.
    fn contains_key(&self, key: &str) -> bool;

    /// Iterate over key-value pairs.
    fn iter(&self) -> Self::Iter;

    /// Get the number of entries in the mapping.
    fn len(&self) -> usize;

    /// Check if the mapping is empty.
    fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

/// A duplicate mapping key reported by a backend-specific mapping adapter.
#[derive(Debug, Clone, PartialEq)]
pub struct MappingDuplicateKey<'a> {
    /// Duplicate key text used for validation paths.
    pub key: &'a str,
    /// Source identifiers and spans of all matching key tokens, if available.
    pub locations: Vec<(Option<&'a str>, Option<SourceSpan>)>,
}

/// A single mapping key/value pair.
pub trait ValidatableMappingPair<'a> {
    /// The type of values in this mapping pair.
    type Value: ValidatableValue + 'a;

    /// Get the key used for schema lookups.
    ///
    /// This returns `None` for keys that must not participate in schema
    /// matching. For example, YAML supports non-string mapping keys, but AVD
    /// schemas define string keys only, so those YAML keys return `None`.
    fn schema_key(&self) -> Option<Cow<'a, str>>;

    /// Get a display representation of the key for paths and diagnostics.
    ///
    /// This must return a stable, human-readable key string even when
    /// [`schema_key`](Self::schema_key) returns `None`, so validation can still
    /// report a useful path for unexpected or ignored keys.
    fn display_key(&self) -> Cow<'a, str>;

    /// Get the mapped value.
    fn value(&self) -> <Self::Value as ValidatableValue>::View<'a>;

    /// Build a coerced mapping entry from this pair's original key and a
    /// coerced value.
    ///
    /// This preserves backend-specific key shape for returned coerced data:
    /// JSON keeps string keys, while YAML can preserve original non-string
    /// keys and mapping-pair spans.
    fn coerced_item(
        &self,
        value: <Self::Value as ValidatableValue>::Coerced,
    ) -> <Self::Value as ValidatableValue>::CoercedMappingItem;

    /// Get the opaque source identifier of the key, if available.
    fn key_source(&self) -> Option<&str> {
        None
    }

    /// Get the source span of the key, if available.
    ///
    /// Used for diagnostics that should point at the key token itself, such as
    /// unexpected-key and deprecation feedback.
    fn key_span(&self) -> Option<SourceSpan> {
        None
    }
}

/// A sequence (array/list) that can be iterated.
pub trait ValidatableSequence<'a> {
    /// The type of values in this sequence.
    type Value: ValidatableValue + 'a;

    /// The sequence-item type yielded by iteration.
    type Item: ValidatableSequenceItem<'a, Value = Self::Value>;

    /// Iterator type for sequence items.
    type Iter: Iterator<Item = Self::Item>;

    /// Iterate over items, retaining their structural metadata.
    fn iter(&self) -> Self::Iter;

    /// Get the number of items in the sequence.
    fn len(&self) -> usize;

    /// Check if the sequence is empty.
    fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

/// A single sequence item, including backend-specific structural metadata.
///
/// Keeping the item separate from its value lets coercion preserve membership
/// metadata, such as a YAML entry's span and header comment, even when items
/// are filtered or reordered before rebuilding a sequence.
pub trait ValidatableSequenceItem<'a> {
    /// The type of value in this sequence item.
    type Value: ValidatableValue + 'a;

    /// Get the item's value.
    fn value(&self) -> <Self::Value as ValidatableValue>::View<'a>;

    /// Build a coerced sequence item retaining this item's structural metadata.
    fn coerced_item(
        &self,
        value: <Self::Value as ValidatableValue>::Coerced,
    ) -> <Self::Value as ValidatableValue>::CoercedSequenceItem;
}

// === Implementations ===

mod serde_json_impl;
mod yaml_parser_impl;

#[cfg(test)]
mod tests;
