# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
from __future__ import annotations

from typing import TYPE_CHECKING

import pytest

from pyavd_utils.schema_store import (
    SchemaInfo,
    SchemaName,
    ValidationInvalidSchemaNameError,
    ValidationSchemaPathError,
    ValidationStoreAlreadyInitializedError,
    get_schema_info,
    init_store_from_file,
)
from pyavd_utils_gen.schema_store import compile_schema_archive

if TYPE_CHECKING:
    from pathlib import Path


@pytest.mark.usefixtures("init_store")
def test_schema_store_init_store_from_file_twice_errors(tmp_path: Path) -> None:
    schema_file = tmp_path / "schemas.json"
    schema_file.write_text("{}", encoding="UTF-8")

    with pytest.raises(ValidationStoreAlreadyInitializedError, match="Initialization can only happen once"):
        init_store_from_file(schema_file)


def test_compile_schema_archive_rejects_invalid_source(tmp_path: Path) -> None:
    source = tmp_path / "schemas.json"
    destination = tmp_path / "schemas.rkyv"
    source.write_text("not JSON", encoding="UTF-8")

    with pytest.raises(RuntimeError, match="Error while loading the Schema Store"):
        compile_schema_archive(source, destination)

    assert not destination.exists()


def test_compile_schema_archive_rejects_invalid_schema(tmp_path: Path) -> None:
    source = tmp_path / "schemas.json"
    destination = tmp_path / "schemas.rkyv"
    source.write_text(r'{"cv_deploy":{"type":"dict","$ref":"eos_config#"}}', encoding="UTF-8")

    with pytest.raises(RuntimeError, match="Unable to resolve schema reference 'eos_config#'"):
        compile_schema_archive(source, destination)

    assert not destination.exists()


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize(
    ("schema_name", "data_path", "expected_schema_type", "expected_primary_key"),
    [
        pytest.param(SchemaName.EosConfig, [], "dict", None, id="eos_config_root"),
        pytest.param(SchemaName.EosConfig, ["ethernet_interfaces"], "list", "name", id="eos_config_top_level_list"),
        pytest.param(SchemaName.EosConfig, ["ethernet_interfaces", "0"], "dict", None, id="eos_config_list_item"),
        pytest.param(SchemaName.EosConfig, ["access_lists", "0", "sequence_numbers"], "list", "sequence", id="eos_config_nested_list"),
        pytest.param(SchemaName.EosConfig, ["access_lists", "sequence_numbers"], None, None, id="eos_config_nested_list_without_index"),
        pytest.param(SchemaName.EosConfig, ["hostname"], "str", None, id="eos_config_scalar_path"),
        pytest.param(SchemaName.EosConfig, ["config_end"], "bool", None, id="eos_config_bool_path"),
        pytest.param(SchemaName.EosConfig, ["ip_access_lists_max_entries"], "int", None, id="eos_config_int_path"),
        pytest.param(SchemaName.EosConfig, ["custom_templates"], "list", None, id="eos_config_list_without_primary_key"),
        pytest.param(SchemaName.EosConfig, ["not_a_schema_key"], None, None, id="eos_config_unknown_path"),
        pytest.param(SchemaName.AvdDesign, ["node_type_keys"], "list", "key", id="avd_design_node_type_keys"),
        pytest.param(SchemaName.AvdDesign, ["connected_endpoints_keys"], "list", "key", id="avd_design_connected_endpoints_keys"),
        pytest.param(SchemaName.AvdDesign, ["network_services_keys"], "list", "name", id="avd_design_network_services_keys"),
    ],
)
def test_schema_store_get_schema_info(
    schema_name: SchemaName, data_path: list[str], expected_schema_type: str | None, expected_primary_key: str | None
) -> None:
    info = get_schema_info(schema_name, data_path)
    if expected_schema_type is None:
        assert info is None
    else:
        assert isinstance(info, SchemaInfo)
        assert info.schema_type == expected_schema_type
        assert info.primary_key == expected_primary_key


@pytest.mark.usefixtures("init_store")
@pytest.mark.parametrize("schema_name", [SchemaName.CvDeploy, SchemaName.EosDesignsFactsProtocol])
def test_schema_store_get_schema_info_unsupported_schema_name_errors(schema_name: SchemaName) -> None:
    with pytest.raises(ValidationInvalidSchemaNameError, match="not supported"):
        get_schema_info(schema_name, [])


@pytest.mark.usefixtures("init_store")
def test_schema_store_get_schema_info_invalid_traversal_errors() -> None:
    with pytest.raises(ValidationSchemaPathError, match="Data path cannot be traversed through this schema node"):
        get_schema_info(SchemaName.EosConfig, ["hostname", "INVALID"])


@pytest.mark.parametrize("schema_name", ["eos_config", "eos_cli_config_gen", "avd_design", "cv_deploy", 0, None])
def test_schema_store_get_schema_info_requires_enum(schema_name: object) -> None:
    with pytest.raises(TypeError, match="SchemaName"):
        get_schema_info(schema_name, [])  # pyright: ignore[reportArgumentType]
