// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.
// TODO: Reevaluate the allow
#![allow(
    missing_docs,
    clippy::as_conversions,
    clippy::cast_possible_truncation,
    clippy::cast_precision_loss,
    clippy::empty_structs_with_brackets,
    clippy::field_scoped_visibility_modifiers,
    clippy::float_cmp,
    clippy::partial_pub_fields,
    clippy::struct_excessive_bools,
    reason = "Existing validation models and tests predate workspace lint inheritance"
)]
#![deny(unused_crate_dependencies)]

#[cfg(test)]
use criterion as _;
#[cfg(test)]
use test_schema_store as _;

mod context;
pub mod feedback;
#[cfg(test)]
mod root_key_tests;
mod validatable;
mod validation;
mod walker;

pub use self::context::Configuration;
pub use self::context::ValidationResult;
pub use self::validatable::MappingDuplicateKey;
pub use self::validatable::ValidatableMapping;
pub use self::validatable::ValidatableMappingPair;
pub use self::validatable::ValidatableSequence;
pub use self::validatable::ValidatableSequenceItem;
pub use self::validatable::ValidatableValue;
pub use self::validation::store::InputValidationResult;
pub use self::validation::store::StoreValidate;
pub use self::validation::store::StoreValidateError;
pub use self::validation::store::StoreValidateInput;
pub use self::validation::store::ValidationOutput;
pub use self::validation::store::YamlValidationResult;
pub use self::validation::store::validate_conformance;
pub use self::validation::store::validate_conformance_with_root_key_resolver;
pub use self::validation::store::validate_consistency_with_root_key_resolver;
