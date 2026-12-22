# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
"""YAML fragment inventories for AVD Design."""

from __future__ import annotations

from ._bindings import _inventory  # pyright: ignore[reportMissingModuleSource]

AvdDesignInventory = _inventory.AvdDesignInventory
FragmentDiagnostic = _inventory.FragmentDiagnostic
FragmentError = _inventory.FragmentError

__all__ = ["AvdDesignInventory", "FragmentDiagnostic", "FragmentError"]
