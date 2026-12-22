# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
"""YAML fragment inventories for AVD Design."""

from __future__ import annotations

from ._bindings import _inventory  # pyright: ignore[reportMissingModuleSource]

AvdDesignInventory = _inventory.AvdDesignInventory
FragmentError = _inventory.FragmentError
ValidationIssue = _inventory.ValidationIssue

__all__ = ["AvdDesignInventory", "FragmentError", "ValidationIssue"]
