// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::sync::OnceLock;

use crate::_bindings;

mod passwords;

static INIT_PY: OnceLock<()> = OnceLock::new();

fn setup_python() {
    INIT_PY.get_or_init(|| {
        pyo3::append_to_inittab!(_bindings);
        pyo3::Python::initialize();
    });
}
