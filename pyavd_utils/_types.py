# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
"""Shared Python types used by schema navigation and validation."""

from typing import Literal, TypeAlias

# The native module supplies the immutable source record.
from ._bindings import _schema_store  # pyright: ignore[reportMissingModuleSource]

DynamicKeySource = Literal[
    "node_type_keys.key",
    "custom_node_type_keys.key",
    "connected_endpoints_keys.key",
    "custom_connected_endpoints_keys.key",
    "network_services_keys.name",
]
"""Root schema declarations supported as sources of dynamic-key types."""

RootKeySource: TypeAlias = _schema_store.DynamicRootKeySource
"""Tagged source of a root schema selection. Each source kind owns its applicable metadata."""
