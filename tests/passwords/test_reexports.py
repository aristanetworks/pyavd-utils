# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.

import pytest

import pyavd_passwords
from pyavd_utils import _bindings, passwords


@pytest.mark.parametrize("name", pyavd_passwords.__all__)
def test_password_reexports(name: str) -> None:
    """The historic import path exposes the standalone package's native functions."""
    assert getattr(passwords, name) is getattr(pyavd_passwords, name)


def test_password_bindings_are_separate() -> None:
    """The general extension no longer bundles password bindings."""
    assert not hasattr(_bindings, "_passwords")
