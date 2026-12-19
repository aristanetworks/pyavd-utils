// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.
//! Python bindings for pyavd-passwords.

#![allow(
    missing_docs,
    clippy::unnecessary_wraps,
    reason = "PyO3-facing API names and test assertions mirror the exported Python module contract"
)]

mod passwords;

#[pyo3::pymodule]
pub mod _bindings {
    #[pymodule_export]
    use crate::passwords::_passwords;
}

#[cfg(test)]
mod tests;
