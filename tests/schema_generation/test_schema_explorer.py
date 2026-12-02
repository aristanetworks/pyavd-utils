# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
"""Observable JSONL contracts for field occurrences and schema semantics."""

import json
from pathlib import Path

import pytest

from pyavd_utils_gen.schema_generation import (
    generate_schema_documentation,
    generate_schema_explorer_jsonl,
    generate_schema_explorer_jsonl_from_paths,
)

ARTIFACTS = Path(__file__).parent / "artifacts"
SOURCE = ARTIFACTS / "schema_explorer_fixture.json"


@pytest.mark.parametrize("root_table_source", ["none", "explicit", "reference"])
def test_documentation_tables_match_markdown_grouping(tmp_path: Path, root_table_source: str) -> None:
    """Both projections inherit tables through roots, fields, and anonymous items."""
    root_table = None if root_table_source == "none" else "root-table"
    expected = {
        "top_level": root_table or "top-level",
        "nested.inherited": root_table or "nested",
        "nested.overridden": "child-table",
        "nested.section.value": "section-table",
        "entries[].inherited": "item-table",
        "entries[].overridden": "child-table",
        "<node_type_keys.key>.inherited": root_table or "node-type-keys.key",
    }

    def leaf(path: str, table: str | None = None) -> dict:
        schema: dict[str, object] = {"type": "str", "description": f"Marker for {path}."}
        if table is not None:
            schema["documentation_options"] = {"table": table}
        return schema

    model: dict[str, object] = {
        "type": "dict",
        "keys": {
            "top_level": leaf("top_level"),
            "nested": {
                "type": "dict",
                "keys": {
                    "inherited": leaf("nested.inherited"),
                    "overridden": leaf("nested.overridden", "child-table"),
                    "section": {
                        "type": "dict",
                        "documentation_options": {"table": "section-table"},
                        "keys": {"value": leaf("nested.section.value")},
                    },
                },
            },
            "entries": {
                "type": "list",
                "items": {
                    "type": "dict",
                    "documentation_options": {"table": "item-table"},
                    "keys": {
                        "inherited": leaf("entries[].inherited"),
                        "overridden": leaf("entries[].overridden", "child-table"),
                    },
                },
            },
        },
        "dynamic_keys": {
            "node_type_keys.key": {"type": "dict", "keys": {"inherited": leaf("<node_type_keys.key>.inherited")}},
        },
    }
    if root_table_source == "explicit":
        model["documentation_options"] = {"table": root_table}
    elif root_table_source == "reference":
        model["$ref"] = "cv_deploy#"
    source = tmp_path / "schemas.json"
    source.write_text(
        json.dumps({"avd_design": model, "cv_deploy": {"type": "dict", "documentation_options": {"table": "root-table"}}}),
        encoding="UTF-8",
    )
    output = tmp_path / "schema.jsonl"
    generate_schema_explorer_jsonl(source, ["avd_design"], output)
    rows = {row["key_path"]: row for row in map(json.loads, output.read_text(encoding="UTF-8").splitlines())}
    destination = tmp_path / "markdown"
    generate_schema_documentation(source, "avd_design", destination)
    markdown = {path.stem: path.read_text(encoding="UTF-8") for path in destination.glob("*.md")}

    for path, table in expected.items():
        assert rows[path]["doc_table"] == table
        # Scalar non-primary fields are not repeated as ancestor/primary-key context.
        assert {name for name, content in markdown.items() if f"Marker for {path}." in content} == {table}
    assert rows["entries"]["doc_table"] == (root_table or "entries")
    assert rows["<node_type_keys.key>"]["doc_table"] == (root_table or "node-type-keys.key")


@pytest.fixture
def rows(tmp_path: Path) -> dict[str, dict]:
    """Index generated fixture rows without discarding their insertion order."""
    output = tmp_path / "schema.jsonl"
    counts = generate_schema_explorer_jsonl(SOURCE, ["avd_design"], output)
    content = output.read_bytes()
    assert content.endswith(b"\n")
    result = [json.loads(line) for line in content.splitlines()]
    assert counts == {"avd_design": len(result)}
    return {row["key_path"]: row for row in result}


def test_occurrence_order_and_anonymous_items(rows: dict[str, dict]) -> None:
    assert list(rows) == [
        "visible",
        "visible.count",
        "visible.name",
        "hidden",
        "hidden_same",
        "hidden_same.secret",
        "plain_hidden",
        "plain_hidden.secret",
        "entries",
        "entries[].name",
        "entries[].enabled",
        "duplicates",
        "duplicates[].name",
        "hidden_items",
        "hidden_items[].secret",
        "deprecated",
        "removed",
        "removed.child",
        "defaults",
        "<node_type_keys.key>",
        "<node_type_keys.key>.value",
    ]
    assert rows["entries[].name"]["parent_path"] == "entries"
    assert rows["entries[].name"]["depth"] == 2
    assert rows["<node_type_keys.key>"]["depth"] == 1
    assert rows["<node_type_keys.key>.value"]["depth"] == 2
    assert all(row["module"] == "avd_design" for row in rows.values())


def test_effective_reference_properties_and_hidden_links(rows: dict[str, dict]) -> None:
    assert rows["visible.count"]["constraints"] == {"min": 0, "max": 5}
    assert rows["visible.count"]["default_value"] == 0
    assert rows["visible.name"]["required"] is True
    assert rows["visible.name"]["constraints"] == {"convert_types": ["int"]}
    assert rows["hidden"]["description"] == "inherited description"
    assert rows["hidden"]["doc_table"] == "shared-table"
    assert rows["hidden"]["cross_ref"] == "cv_deploy#/keys/base"
    assert rows["visible"]["cross_ref"] is None
    assert rows["hidden_same"]["cross_ref"] is None
    assert "hidden.name" not in rows
    assert rows["hidden_same.secret"]["var_type"] == "str"
    assert rows["plain_hidden.secret"]["parent_path"] == "plain_hidden"
    assert rows["hidden_items[].secret"]["parent_path"] == "hidden_items"


@pytest.mark.parametrize("location", ["root", "key", "items", "dynamic_key"])
@pytest.mark.parametrize("reference_kind", ["inline", "same_schema", "cross_schema"])
def test_hidden_keys_only_prune_cross_schema_references(tmp_path: Path, location: str, reference_kind: str) -> None:
    """Preserve the original Explorer expansion rule, including anonymous list items."""
    hidden = {
        "type": "dict",
        "documentation_options": {"hide_keys": True},
        "keys": {"name": {"type": "str", "required": True}},
    }
    schemas: dict = {"cv_deploy": hidden}
    if reference_kind == "inline":
        field = hidden
    else:
        target = "avd_design#/$defs/hidden" if reference_kind == "same_schema" else "cv_deploy#"
        field = {"type": "dict", "$ref": target, "documentation_options": {"hide_keys": True}}
    if location == "root":
        model = {**field}
        expected_paths = ["name"]
    elif location == "items":
        model = {"type": "dict", "keys": {"entries": {"type": "list", "primary_key": "name", "items": field}}}
        expected_paths = ["entries", "entries[].name"]
    elif location == "dynamic_key":
        model = {"type": "dict", "dynamic_keys": {"node_type_keys.key": field}}
        expected_paths = ["<node_type_keys.key>", "<node_type_keys.key>.name"]
    else:
        model = {"type": "dict", "keys": {"hidden": field}}
        expected_paths = ["hidden", "hidden.name"]
    model["$defs"] = {"hidden": hidden}
    schemas["avd_design"] = model
    source = tmp_path / "schemas.json"
    source.write_text(json.dumps(schemas), encoding="UTF-8")
    output = tmp_path / "schema.jsonl"
    generate_schema_explorer_jsonl(source, ["avd_design"], output)
    result = [json.loads(line) for line in output.read_text(encoding="UTF-8").splitlines()]

    if reference_kind == "cross_schema":
        assert [row["key_path"] for row in result] == expected_paths[:-1]
        if location in {"key", "dynamic_key"}:
            assert result[0]["cross_ref"] == "cv_deploy#"
    else:
        assert [row["key_path"] for row in result] == expected_paths
        assert result[-1]["var_type"] == "str"
        assert result[-1]["required"] is True
        assert all(row["cross_ref"] is None for row in result)
        if location == "items":
            assert result[-1]["primary_key"] is True
            assert result[-1]["parent_path"] == "entries"


def test_list_context_and_item_table(rows: dict[str, dict]) -> None:
    primary = rows["entries[].name"]
    assert primary["required"] is True
    assert primary["primary_key"] is True
    assert primary["unique_key"] is True
    assert primary["doc_table"] == "item-table"
    assert rows["entries"]["doc_table"] == "entries"
    assert rows["entries[].enabled"]["primary_key"] is False
    duplicates = rows["duplicates[].name"]
    assert duplicates["primary_key"] is True
    assert duplicates["unique_key"] is False


def test_deprecation_does_not_change_constraint_extraction(rows: dict[str, dict]) -> None:
    deprecated = rows["deprecated"]
    assert deprecated["var_type"] == "list(deprecated)"
    assert deprecated["deprecated"] is True
    assert deprecated["removed"] is False
    assert deprecated["constraints"] == {
        "min_length": 1,
        "items": {"type": "str", "valid_values": ["one", "two"], "min_length": 1},
    }
    assert rows["removed"]["removed"] is True
    assert rows["removed"]["deprecated"] is False
    assert "removed.child" in rows


def test_defaults_are_json_values_not_strings(rows: dict[str, dict]) -> None:
    assert rows["entries"]["default_value"] == []
    assert rows["entries[].enabled"]["default_value"] is False
    assert rows["visible.count"]["default_value"] == 0
    assert rows["visible.name"]["default_value"] is None
    assert rows["defaults"]["default_value"] == {"answer": 0, "enabled": False, "names": ["é"], "nested": {"nullable": None}}


def test_named_paths_and_store_have_identical_jsonl(tmp_path: Path) -> None:
    schemas = json.loads(SOURCE.read_text(encoding="UTF-8"))
    sources = {}
    for name, schema in schemas.items():
        path = tmp_path / f"{name}.json"
        path.write_text(json.dumps(schema), encoding="UTF-8")
        sources[name] = path
    from_store = tmp_path / "store.jsonl"
    from_paths = tmp_path / "paths.jsonl"
    names = ["avd_design", "eos_designs_facts_protocol", "cv_deploy"]
    assert generate_schema_explorer_jsonl(SOURCE, names, from_store) == generate_schema_explorer_jsonl_from_paths(sources, names, from_paths)
    assert from_store.read_bytes() == from_paths.read_bytes()
    counts = generate_schema_explorer_jsonl(SOURCE, names, from_store)
    assert counts == {"avd_design": 21, "eos_designs_facts_protocol": 0, "cv_deploy": 3}
    modules = [json.loads(line)["module"] for line in from_store.read_text(encoding="UTF-8").splitlines()]
    assert modules == ["avd_design"] * 21 + ["cv_deploy"] * 3


@pytest.mark.parametrize(
    ("names", "error", "message"),
    [
        (["avd_design", "avd_design"], ValueError, "must be unique"),
        (["avd_design", "absent"], RuntimeError, "absent"),
    ],
)
def test_invalid_selection_preserves_existing_output(tmp_path: Path, names: list[str], error: type[Exception], message: str) -> None:
    destination = tmp_path / "schema.jsonl"
    destination.write_bytes(b"existing output")
    with pytest.raises(error, match=message):
        generate_schema_explorer_jsonl(SOURCE, names, destination)
    assert destination.read_bytes() == b"existing output"
    assert set(tmp_path.iterdir()) == {destination}


def test_invalid_reference_preserves_existing_output(tmp_path: Path) -> None:
    source = tmp_path / "invalid.json"
    source.write_text(json.dumps({"avd_design": {"type": "dict", "keys": {"broken": {"type": "dict", "$ref": "eos_config#"}}}}), encoding="UTF-8")
    destination = tmp_path / "schema.jsonl"
    destination.write_bytes(b"existing output")
    with pytest.raises(RuntimeError, match="eos_config"):
        generate_schema_explorer_jsonl(source, ["avd_design"], destination)
    assert destination.read_bytes() == b"existing output"


def test_output_parent_is_caller_owned(tmp_path: Path) -> None:
    destination = tmp_path / "absent" / "schema.jsonl"
    with pytest.raises(RuntimeError, match="writing Schema Explorer JSONL"):
        generate_schema_explorer_jsonl(SOURCE, ["avd_design"], destination)
    assert not destination.parent.exists()


def test_hidden_descendants_still_receive_complete_schema_analysis(tmp_path: Path) -> None:
    source = tmp_path / "invalid.json"
    source.write_text(
        json.dumps(
            {
                "avd_design": {
                    "type": "dict",
                    "keys": {
                        "hidden": {"type": "dict", "documentation_options": {"hide_keys": True}, "keys": {"broken": {"type": "dict", "$ref": "eos_config#"}}},
                    },
                }
            }
        ),
        encoding="UTF-8",
    )
    destination = tmp_path / "schema.jsonl"
    with pytest.raises(RuntimeError, match="eos_config"):
        generate_schema_explorer_jsonl(source, ["avd_design"], destination)
    assert not destination.exists()


def test_reference_chain_and_explicit_unhide(tmp_path: Path) -> None:
    source = tmp_path / "schemas.json"
    source.write_text(
        json.dumps(
            {
                "cv_deploy": {"type": "dict", "keys": {"value": {"type": "str"}}},
                "avd_design": {
                    "type": "dict",
                    "$defs": {
                        "wrapper": {"type": "dict", "$ref": "cv_deploy#", "documentation_options": {"hide_keys": True}},
                    },
                    "keys": {
                        "hidden": {"type": "dict", "$ref": "avd_design#/$defs/wrapper"},
                        "visible": {"type": "dict", "$ref": "avd_design#/$defs/wrapper", "documentation_options": {"hide_keys": False}},
                    },
                },
            }
        ),
        encoding="UTF-8",
    )
    destination = tmp_path / "schema.jsonl"
    generate_schema_explorer_jsonl(source, ["avd_design"], destination)
    rows = [json.loads(line) for line in destination.read_text(encoding="UTF-8").splitlines()]
    assert [row["key_path"] for row in rows] == ["hidden", "visible", "visible.value"]
    assert rows[0]["cross_ref"] == "cv_deploy#"
    assert rows[1]["cross_ref"] is None
