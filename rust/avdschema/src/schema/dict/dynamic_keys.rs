// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use ordermap::OrderMap;

/// Supported root-level sources of dynamic-key schema declarations.
///
/// These sources cover the supported AVD 4.x and 5.x schemas. Concrete input key names remain
/// unrestricted; this enum identifies the declaration supplying their schema, not those names.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum DynamicKeySource {
    /// Standard node types.
    NodeTypes,
    /// Custom node types.
    CustomNodeTypes,
    /// Standard connected endpoints.
    ConnectedEndpoints,
    /// Custom connected endpoints.
    CustomConnectedEndpoints,
    /// Network services.
    NetworkServices,
}

impl DynamicKeySource {
    /// Path naming this source's declaration in the root schema's `dynamic_keys` mapping.
    pub const fn path(self) -> &'static str {
        match self {
            Self::NodeTypes => "node_type_keys.key",
            Self::CustomNodeTypes => "custom_node_type_keys.key",
            Self::ConnectedEndpoints => "connected_endpoints_keys.key",
            Self::CustomConnectedEndpoints => "custom_connected_endpoints_keys.key",
            Self::NetworkServices => "network_services_keys.name",
        }
    }
}

/// A schema or caller named a dynamic-key source outside the supported set.
#[derive(Clone, Debug, derive_more::Display)]
#[display("Unsupported dynamic-key source '{path}'")]
pub struct UnsupportedDynamicKeySource {
    /// Unrecognized source declaration path.
    pub path: String,
}

impl std::error::Error for UnsupportedDynamicKeySource {}

impl TryFrom<&str> for DynamicKeySource {
    type Error = UnsupportedDynamicKeySource;

    fn try_from(path: &str) -> Result<Self, Self::Error> {
        match path {
            "node_type_keys.key" => Ok(Self::NodeTypes),
            "custom_node_type_keys.key" => Ok(Self::CustomNodeTypes),
            "connected_endpoints_keys.key" => Ok(Self::ConnectedEndpoints),
            "custom_connected_endpoints_keys.key" => Ok(Self::CustomConnectedEndpoints),
            "network_services_keys.name" => Ok(Self::NetworkServices),
            _ => Err(UnsupportedDynamicKeySource {
                path: path.to_owned(),
            }),
        }
    }
}

/// Maps a concrete input key to the source whose schema should validate it.
///
/// Used when the dynamic key cannot be inferred from input/default schema data,
/// for example when LSP comments identify the intended dynamic-key source.
/// Callers resolving both static and dynamic schema keys should give static
/// schema keys precedence over these overrides.
pub type DynamicKeyOverrides = OrderMap<String, DynamicKeySource>;

#[cfg(test)]
mod tests {
    use super::DynamicKeySource;

    #[test]
    fn source_paths_round_trip_and_reject_unknown_values() {
        for source in [
            DynamicKeySource::NodeTypes,
            DynamicKeySource::CustomNodeTypes,
            DynamicKeySource::ConnectedEndpoints,
            DynamicKeySource::CustomConnectedEndpoints,
            DynamicKeySource::NetworkServices,
        ] {
            assert_eq!(DynamicKeySource::try_from(source.path()).unwrap(), source);
        }
        for path in ["unsupported", "node_type_keys", "NodeTypes", ""] {
            assert_eq!(DynamicKeySource::try_from(path).unwrap_err().path, path);
        }
    }
}
