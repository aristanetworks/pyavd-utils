# Copyright (c) 2026 Arista Networks, Inc.
# Use of this source code is governed by the Apache License 2.0
# that can be found in the LICENSE file.
"""
Generate typed Rust views, native Python binding annotations, and nested Python typing stubs.

Each schema has a public root class. Dictionary children, collections, and item classes live
inside their source hierarchy; references retain canonical identities across schema roots.
Primary-key collections return thin item subclasses strengthening key presence without
changing the reusable item model or duplicating its field descriptors and data access.
Python declarations form a stub-only package: one module per schema root, shared native
base contracts, and an initializer exposing the native module's public API. Splitting those
declarations does not create Python runtime modules or change native class identities.
"""

from __future__ import annotations

import ast
import hashlib
import json
import keyword
import re
import shutil
from typing import TYPE_CHECKING, Any

from .schema_generation import build_nominal_model_registry

if TYPE_CHECKING:
    from pathlib import Path

_RUST_KEYWORDS = frozenset(
    [
        "abstract",
        "as",
        "async",
        "await",
        "become",
        "box",
        "break",
        "const",
        "continue",
        "crate",
        "do",
        "dyn",
        "else",
        "enum",
        "extern",
        "false",
        "final",
        "fn",
        "for",
        "gen",
        "if",
        "impl",
        "in",
        "let",
        "loop",
        "macro",
        "match",
        "mod",
        "move",
        "mut",
        "override",
        "priv",
        "pub",
        "ref",
        "return",
        "self",
        "Self",
        "static",
        "struct",
        "super",
        "trait",
        "true",
        "try",
        "type",
        "typeof",
        "union",
        "unsafe",
        "unsized",
        "use",
        "virtual",
        "where",
        "while",
        "yield",
    ]
)
_PYTHON_SCALAR_TYPES = {"Bool": "bool", "Int": "int", "Str": "str"}


def generate_data_views(
    source: Path,
    schema_name: str,
    rust_destination: Path,
    pyi_destination: Path,
    rust_root_name: str,
    python_root_name: str,
    root_keys: list[str] | None = None,
    reused_schemas: dict[str, tuple[str, str]] | None = None,
    python_feature: str | None = None,
) -> None:
    """
    Generate checked-in Rust views, native Python bindings, and Python typing declarations.

    Args:
        source: Combined source schema containing ``schema_name``.
        schema_name: Name of the schema root to generate from.
        rust_destination: Destination for the Rust model registry root. Generated schema modules
            are written below a sibling directory with the same stem, replacing any previous
            generated module tree.
        pyi_destination: Generated stub-package directory. Its initializer re-exports the
            public roots; each root has its own module and shares bases from ``_base.pyi``.
            Files directly inside this directory ending in ``.pyi`` are generator-owned.
            This directory must be outside the generated Rust module tree.
        rust_root_name: Public Rust name of the root model, using Rust naming conventions.
        python_root_name: Public Python name of the root model, using Python naming conventions.
        root_keys: Optional static root keys to expose. Descendants of selected keys
            remain complete, while unselected root branches are omitted from the
            generated API. The runtime data archive remains complete.
        reused_schemas: Schema names whose complete generated model catalogs should be
            reused for pure cross-schema references. Values contain the Rust and Python
            root names respectively.
        python_feature: Optional Cargo feature of the generated crate that enables Python
            binding metadata. Rust models and descriptors are always available. Without a
            feature name, Python metadata is compiled unconditionally.
    """
    rust_module_directory = rust_destination.with_suffix("").resolve()
    if pyi_destination.resolve().is_relative_to(rust_module_directory):
        msg = "The stub package must be outside the generated Rust module tree"
        raise ValueError(msg)
    reused_schemas = reused_schemas or {}
    registry = build_nominal_model_registry(source, schema_name, list(reused_schemas))
    # The registry emits canonical schema identities in requested order: reusable roots first,
    # then the primary root. Associate display names by that order so historical aliases resolve
    # through Rust's SchemaName parser without duplicating its spelling rules in Python.
    root_names = dict(zip(registry["roots"], [*reused_schemas.values(), (rust_root_name, python_root_name)], strict=True))
    python_root_names = {name: names[1] for name, names in root_names.items()}
    rust_root_names = {name: names[0] for name, names in root_names.items()}
    # Allocate names before projection so selected branches keep their canonical identities,
    # even when the enclosing source model of an external reference is not itself exposed.
    names = _model_names(list(registry["models"]), list(registry["fields"]), python_root_names)
    if root_keys is not None:
        registry = _project_registry(registry, root_keys)
    models = list(registry["models"])
    fields = list(registry["fields"])
    root_model = int(registry["root"])
    rust_sources = _render_rust(registry, models, fields, rust_root_names, names, python_feature)
    _write_rust(rust_destination, rust_sources)
    root_modules = {python_root_names[schema]: _rust_module_identifier(root_name) for schema, root_name in rust_root_names.items()}
    stubs = _render_pyi(models, fields, names, rust_root_name, root_model, root_modules)
    pyi_destination.mkdir(parents=True, exist_ok=True)
    for path in pyi_destination.glob("*.pyi"):
        if path.name not in stubs:
            path.unlink()
    for filename, content in stubs.items():
        (pyi_destination / filename).write_text(content, encoding="UTF-8")


def _project_registry(registry: dict[str, Any], root_keys: list[str]) -> dict[str, Any]:
    """Select primary root branches while retaining complete reusable schema catalogs."""
    root = int(registry["root"])
    fields_by_parent: dict[int, list[dict[str, Any]]] = {}
    for field in registry["fields"]:
        fields_by_parent.setdefault(int(field["parent"]), []).append(field)

    available_root_keys = {key for field in fields_by_parent.get(root, []) if (relation := _relation(field))[0] == "Key" and (key := relation[1]) is not None}
    requested_root_keys = set(root_keys)
    unknown_root_keys = requested_root_keys - available_root_keys
    if unknown_root_keys:
        unknown = ", ".join(sorted(unknown_root_keys))
        msg = f"unknown static root key(s) for data-views generation: {unknown}"
        raise ValueError(msg)

    selected_models = {int(root_id) for root_id in registry["roots"].values()}
    selected_fields: set[int] = set()
    pending_models = sorted(selected_models)
    while pending_models:
        parent = pending_models.pop()
        for field in fields_by_parent.get(parent, []):
            relation_kind, relation_value = _relation(field)
            if parent == root and (relation_kind != "Key" or relation_value not in requested_root_keys):
                continue
            selected_fields.add(int(field["id"]))
            target_kind, target = _target(field)
            if target_kind == "Model" and int(target) not in selected_models:
                selected_models.add(int(target))
                pending_models.append(int(target))

    digest = hashlib.sha256()
    digest.update(bytes(registry["registry_hash"]))
    for key in sorted(requested_root_keys):
        encoded_key = key.encode()
        digest.update(len(encoded_key).to_bytes(8, "little"))
        digest.update(encoded_key)

    projected_fields = [dict(field) for field in registry["fields"] if int(field["id"]) in selected_fields]
    next_slots: dict[int, int] = {}
    for field in projected_fields:
        parent = int(field["parent"])
        field["slot"] = next_slots.get(parent, 0)
        next_slots[parent] = int(field["slot"]) + 1
    return {
        **registry,
        "models": [model for model in registry["models"] if int(model["id"]) in selected_models],
        "fields": projected_fields,
        "registry_hash": list(digest.digest()),
    }


def _model_names(models: list[dict[str, Any]], fields: list[dict[str, Any]], root_names: dict[str, str]) -> dict[int, str]:
    """
    Name canonical models within their source hierarchy, independently of reference order.

    Collections and their item classes are siblings. A primary-key collection owns a thin
    ``<Collection>Item`` subclass; its reusable dictionary is named ``<Collection>ItemBase``.
    References retain the target's canonical name rather than declaring another model.
    Names are disambiguated within each enclosing class, including its property names.
    """
    names: dict[int, str] = {}
    by_path = {tuple(model["path"]): model for model in models}
    by_parent: dict[int, list[dict[str, Any]]] = {}
    for field in fields:
        by_parent.setdefault(int(field["parent"]), []).append(field)
    used: dict[str, set[str]] = {}
    properties: dict[str, set[str]] = {}

    def assign(model: dict[str, Any]) -> str:
        model_id = int(model["id"])
        if model_id in names:
            return names[model_id]
        path = tuple(model["path"])
        if len(path) == 1:
            scope, candidate = "", root_names[str(path[0])]
        elif path[-1] == "items" and path[:-1] in by_path:
            parent = by_path[path[:-1]]
            scope, _, collection = assign(parent).rpartition(".")
            suffix = "ItemBase" if parent.get("primary_key_fields") else "Item"
            candidate = collection + suffix
        else:
            parent = by_path[path[:-2]]
            scope, candidate = assign(parent), _pascal(str(path[-1]))
            if path[-2] == "dynamic_keys":
                scope += "._DynamicKeys"
                dynamic_field = next(field for field in by_parent[int(parent["id"])] if _relation(field) == ("DynamicKey", path[-1]))
                candidate = _pascal(_dynamic_group(dynamic_field))
            if not candidate or candidate[0].isdigit():
                candidate = f"Field{candidate}"
        reserved = used.setdefault(scope, set())
        if candidate in properties.get(scope, set()):
            candidate += "Model"
        base = candidate
        suffix = 2
        contextual = bool(model.get("primary_key_fields"))
        while candidate in reserved or (contextual and f"{candidate}Item" in reserved):
            candidate = f"{base}{suffix}"
            suffix += 1
        reserved.add(candidate)
        if contextual:
            reserved.add(f"{candidate}Item")
        name = f"{scope}.{candidate}" if scope else candidate
        names[model_id] = name
        properties[name] = set(_field_names(by_parent.get(model_id, [])).values())
        used.setdefault(name, set()).update(properties[name])
        return name

    for model in models:
        assign(model)
    return names


def _pascal(value: str) -> str:
    return "".join(part.capitalize() for part in re.split(r"[^A-Za-z0-9]+", value) if part)


def _dynamic_group(field: dict[str, Any]) -> str:
    """Use the schema display name, as in the legacy grouped API, or the selector root."""
    display_name = field.get("display_name")
    name = str(display_name).replace(" ", "_").lower() if display_name else str(_relation(field)[1]).split(".", maxsplit=1)[0]
    return _identifier(name)


def _schema_identity(identity: dict[str, int]) -> str:
    """Render an identity into the exact compiled schema paired with generated models."""
    kind, index = next(iter(identity.items()))
    return f"{kind}({index})"


def _identifier(value: str) -> str:
    identifier = re.sub(r"\W", "_", value)
    if not identifier or identifier[0].isdigit() or keyword.iskeyword(identifier) or identifier in _RUST_KEYWORDS:
        identifier = f"field_{identifier}"
    return identifier


def _rust_module_identifier(value: str) -> str:
    """Convert a schema relationship name into a snake-case Rust module identifier."""
    identifier = re.sub(r"([a-z0-9])([A-Z])", r"\1_\2", value)
    identifier = re.sub(r"\W", "_", identifier).lower()
    if not identifier or identifier[0].isdigit() or identifier in _RUST_KEYWORDS:
        identifier = f"field_{identifier}"
    return identifier


def _rust_type_identifier(value: str) -> str:
    """Convert a schema relationship name into a PascalCase Rust type identifier."""
    return _pascal(_rust_module_identifier(value))


def _relation(field: dict[str, Any]) -> tuple[str, str | None]:
    relation = field["relation"]
    if relation == "Item":
        return ("Item", None)
    if "Key" in relation:
        return ("Key", str(relation["Key"]))
    return ("DynamicKey", str(relation["DynamicKey"]))


def _target(field: dict[str, Any]) -> tuple[str, int | str]:
    target = field["target"]
    if "Model" in target:
        return ("Model", int(target["Model"]))
    return ("Scalar", str(target["Scalar"]))


def _python_scalar_type(target: int | str) -> str:
    """Return the native Python type exposed for one scalar target."""
    try:
        return _PYTHON_SCALAR_TYPES[str(target)]
    except KeyError as error:
        msg = f"unsupported scalar target for Python declarations: {target}"
        raise ValueError(msg) from error


def _primary_key_fields(
    model: dict[str, Any],
    models: dict[int, dict[str, Any]],
    by_parent: dict[int, list[dict[str, Any]]],
) -> list[dict[str, Any]]:
    """Resolve item key-presence guarantees independently of key uniqueness."""
    primary_key_names = [str(name) for name in model.get("primary_key_fields", [])]
    if not primary_key_names:
        return []
    model_id = int(model["id"])
    item = next((field for field in by_parent.get(model_id, []) if _relation(field)[0] == "Item"), None)
    if item is None:
        msg = f"primary-key list model {model_id} has no item relationship"
        raise ValueError(msg)
    target_kind, target = _target(item)
    if target_kind != "Model" or models.get(int(target), {}).get("kind") != "Dict":
        msg = f"primary-key list model {model_id} does not contain dictionary items"
        raise ValueError(msg)
    item_fields = {
        relation_value: field
        for field in by_parent.get(int(target), [])
        if (relation_kind := _relation(field))[0] == "Key" and (relation_value := relation_kind[1]) is not None
    }
    resolved = []
    for name in primary_key_names:
        field = item_fields.get(name)
        if field is None:
            msg = f"primary-key list model {model_id} primary-key field {name!r} is missing"
            raise ValueError(msg)
        if _target(field)[0] != "Scalar":
            msg = f"primary-key list model {model_id} primary-key field {name!r} is not scalar"
            raise ValueError(msg)
        resolved.append(field)
    return resolved


def _render_rust(
    registry: dict[str, Any],
    models: list[dict[str, Any]],
    fields: list[dict[str, Any]],
    root_names: dict[str, str],
    names: dict[int, str],
    python_feature: str | None,
) -> dict[tuple[str, ...], str]:
    """
    Render schema roots and one source file per locally defined root-level model.

    Each key's file contains its model and all descendant namespaces. Schema-root modules
    re-export the file's model while keeping its module public for naming descendant types.
    File ownership follows schema keys, independently of documentation grouping.
    """
    root_modules = {schema_name: _rust_module_identifier(root_name) for schema_name, root_name in root_names.items()}
    models_by_id = {int(model["id"]): model for model in models}
    by_parent: dict[int, list[dict[str, Any]]] = {}
    for field in fields:
        by_parent.setdefault(int(field["parent"]), []).append(field)
    # Python names are the only binding-specific model annotation. Field shape, slots, and
    # relationship targets are derived by the attribute macro from the declaration itself.
    python_names = {int(model["id"]): names[int(model["id"])] for model in _python_visible_models(models, by_parent, int(registry["root"]))}
    output = [
        "// Copyright (c) 2026 Arista Networks, Inc.\n",
        "// Generated from the AVD schema. Do not edit by hand.\n\n",
        f"const REGISTRY_HASH: [u8; 32] = [{', '.join(str(value) for value in registry['registry_hash'])}];\n",
        "/// Exact combined schema archive required for generated schema-node identities.\n",
        f"pub const SCHEMA_HASH: [u8; 32] = [{', '.join(str(value) for value in registry['schema_hash'])}];\n",
    ]
    module_outputs: dict[tuple[str, ...], list[str]] = {}
    visited: set[int] = set()
    locations: dict[int, tuple[str, ...]] = {}
    for schema_name, root_id in registry["roots"].items():
        root_name = root_names[schema_name]
        root_module = root_modules[schema_name]
        output.append(f"pub mod {root_module};\n")
        root_output = module_outputs.setdefault((root_module,), [])
        root_output.extend(
            _render_rust_model(
                int(root_id),
                _rust_type_identifier(root_name),
                None,
                schema_name,
                (root_module,),
                models_by_id,
                by_parent,
                locations,
                visited,
                "",
                module_outputs,
                python_names,
                python_feature,
            )
        )
    primary_schema_name = next(name for name, root_id in registry["roots"].items() if int(root_id) == int(registry["root"]))
    primary_root_name = _rust_type_identifier(root_names[primary_schema_name])
    output.extend(
        [
            "pub const REGISTRY: ::data_views::ModelRegistry = ::data_views::ModelRegistry {\n",
            (f"    root_model: <{root_modules[primary_schema_name]}::{primary_root_name}<'static> as ::data_views::ArchiveModel>::DESCRIPTOR,\n"),
            "    hash: REGISTRY_HASH,\n",
            "};\n",
        ]
    )
    if visited != models_by_id.keys():
        missing = ", ".join(str(model_id) for model_id in sorted(models_by_id.keys() - visited))
        msg = f"nominal model registry contains unreachable model(s): {missing}"
        raise ValueError(msg)
    return {(): "".join(output)} | {path: "".join(parts) for path, parts in module_outputs.items()}


def _write_rust(destination: Path, sources: dict[tuple[str, ...], str]) -> None:
    """Replace one generated Rust module tree with deterministic source files."""
    module_directory = destination.with_suffix("")
    if module_directory.exists():
        if not module_directory.is_dir():
            msg = f"generated Rust module path is not a directory: {module_directory}"
            raise ValueError(msg)
        shutil.rmtree(module_directory)
    destination.parent.mkdir(parents=True, exist_ok=True)
    destination.write_text(sources[()], encoding="UTF-8")
    header = "// Copyright (c) 2026 Arista Networks, Inc.\n// Generated from the AVD schema. Do not edit by hand.\n\n"
    for module_path, source in sorted(sources.items()):
        if not module_path:
            continue
        module_file = module_directory.joinpath(*module_path[:-1], f"{module_path[-1]}.rs")
        module_file.parent.mkdir(parents=True, exist_ok=True)
        module_file.write_text(f"{header}{source}", encoding="UTF-8")


def _render_rust_model(
    model_id: int,
    type_name: str,
    namespace_name: str | None,
    schema_name: str,
    scope: tuple[str, ...],
    models: dict[int, dict[str, Any]],
    by_parent: dict[int, list[dict[str, Any]]],
    locations: dict[int, tuple[str, ...]],
    visited: set[int],
    indent: str,
    module_outputs: dict[tuple[str, ...], list[str]],
    python_names: dict[int, str],
    python_feature: str | None,
) -> list[str]:
    """
    Render one nominal model, using files only at the schema root's immediate keys.

    Descendant modules stay inline in their root key's file. ``scope`` tracks the Rust module
    containing the declaration, so references remain correct when a file owns its root model.
    """
    if model_id in visited:
        msg = f"nominal model {model_id} is reachable from more than one relationship"
        raise ValueError(msg)
    visited.add(model_id)
    locations[model_id] = (*scope, type_name)
    model = models.get(model_id)
    if model is None:
        msg = f"nominal model registry references missing model {model_id}"
        raise ValueError(msg)

    kind = str(model["kind"])
    fields = by_parent.get(model_id, [])
    accessor_names = _field_names(fields)
    child_names = _rust_child_names(fields, frozenset({type_name}))
    item = None
    if kind == "List":
        item = next((field for field in fields if _relation(field)[0] == "Item"), None)
    primary_keys = _primary_key_fields(model, models, by_parent) if kind == "List" else []
    options = []
    if kind == "List":
        options.append("list")
        if primary_keys:
            item_fields = by_parent[int(primary_keys[0]["parent"])]
            key_accessors = _field_names(item_fields)
            key_names = ", ".join(key_accessors[int(field["id"])] for field in primary_keys)
            list_kind = "indexed_list" if model["indexed"] else "list"
            options = [list_kind, f"primary_key({key_names})"]
    if model_id in python_names:
        python_options = f"name = {json.dumps(python_names[model_id])}, schema = {_schema_identity(model['schema_id'])}"
        if python_feature is not None:
            python_options += f", feature = {json.dumps(python_feature)}"
        if primary_keys:
            python_options += f", item_name = {json.dumps(_keyed_item_name(model, python_names))}"
        options.append(f"python({python_options})")
    attribute_options = f"({', '.join(options)})" if options else ""
    output = [
        f"{indent}#[::data_views::data_view{attribute_options}]\n",
        f"{indent}pub struct {type_name}<'a, Mode> ",
    ]
    if kind == "Dict":
        output.append("{\n")
        for field in fields:
            relation_kind, key = _relation(field)
            if key is None:
                continue
            target_type = _rust_target(field, models, child_names, namespace_name, schema_name, scope, locations)
            attributes = []
            if model_id in python_names:
                attributes.append(f"schema = {_schema_identity(field['schema_id'])}")
            attribute = ""
            if relation_kind == "DynamicKey":
                attribute = f"dynamic = {json.dumps(key)}"
                if model_id in python_names:
                    attributes.append(f"python_name = {json.dumps(_dynamic_group(field))}")
            elif accessor_names[int(field["id"])] != key:
                attribute = f"rename = {json.dumps(key)}"
            if field["relaxed"]:
                attribute = f"{attribute}, relaxed" if attribute else "relaxed"
            if attribute:
                attributes.append(attribute)
            attribute = ", ".join(attributes)
            if attribute:
                output.append(f"{indent}    #[data_view({attribute})]\n")
            wrapper = f"::data_views::RequiredValue<{target_type}, Mode>" if field["required"] else f"::data_views::Field<{target_type}>"
            output.append(f"{indent}    pub {accessor_names[int(field['id'])]}: {wrapper},\n")
        output.append(f"{indent}}}\n")
    elif item is None:
        output.append(";\n")
    else:
        target_type = _rust_target(item, models, child_names, namespace_name, schema_name, scope, locations)
        wrapper = f"::data_views::RequiredValue<{target_type}, Mode>" if item["required"] else f"::data_views::Field<{target_type}>"
        attribute = "#[data_view(relaxed)] " if item["relaxed"] else ""
        output.append(f"({attribute}{wrapper});\n")
    model_fields = [field for field in fields if _target(field)[0] == "Model"]
    if not model_fields:
        return output

    child_indent = indent
    inline_namespace = False
    if namespace_name is not None:
        output.append(f"\n{indent}pub mod {namespace_name} {{\n")
        child_indent += "    "
        inline_namespace = True
    for field in model_fields:
        target_kind, target = _target(field)
        if target_kind != "Model":  # pragma: no cover - filtered above
            continue
        target_id = int(target)
        target_model = models[target_id]
        if str(target_model["path"][0]) != schema_name:
            continue
        module_name, child_type_name = child_names[int(field["id"])]
        if len(scope) == 1:
            output.append(f"\n{indent}pub mod {module_name};\n")
            output.append(f"{indent}pub use {module_name}::{child_type_name};\n")
            module_outputs[(*scope, module_name)] = _render_rust_model(
                target_id,
                child_type_name,
                None,
                schema_name,
                (*scope, module_name),
                models,
                by_parent,
                locations,
                visited,
                "",
                module_outputs,
                python_names,
                python_feature,
            )
            # Other schemas use the parent facade for this model. Its descendants retain
            # their public module paths, such as devices::Item.
            locations[target_id] = (*scope, child_type_name)
            continue
        output.append("\n")
        output.extend(
            _render_rust_model(
                target_id,
                child_type_name,
                module_name,
                schema_name,
                (*scope, namespace_name) if namespace_name is not None else scope,
                models,
                by_parent,
                locations,
                visited,
                child_indent,
                module_outputs,
                python_names,
                python_feature,
            )
        )
    if inline_namespace:
        output.append(f"{indent}}}\n")
    return output


def _field_names(fields: list[dict[str, Any]]) -> dict[int, str]:
    """Disambiguate normalized accessors without changing schema keys or declaration order."""
    bases = {int(field["id"]): _identifier(str(_relation(field)[1])) for field in fields if _relation(field)[1] is not None}
    counts: dict[str, int] = {}
    for base in bases.values():
        counts[base] = counts.get(base, 0) + 1
    names: dict[int, str] = {}
    occupied = set(bases.values())
    for field_id, base in bases.items():
        candidate = base if counts[base] == 1 else f"{base}_slot_{field_id}"
        while candidate in names.values() or (candidate != base and candidate in occupied):
            candidate += "_"
        names[field_id] = candidate
    return names


def _rust_child_names(fields: list[dict[str, Any]], reserved_types: frozenset[str]) -> dict[int, tuple[str, str]]:
    """Build deterministic module and type names for child collection relationships."""
    bases: dict[int, tuple[str, str]] = {}
    module_counts: dict[str, int] = {}
    type_counts: dict[str, int] = {}
    for field in fields:
        if _target(field)[0] != "Model":
            continue
        field_id = int(field["id"])
        relation_kind, value = _relation(field)
        if relation_kind == "Key" and value is not None:
            module_base = _rust_module_identifier(value)
            type_base = _rust_type_identifier(value)
        elif relation_kind == "Item":
            module_base = "item"
            type_base = "Item"
        else:
            module_base = f"dynamic_slot_{field_id}"
            type_base = f"DynamicSlot{field_id}"
        bases[field_id] = (module_base, type_base)
        module_counts[module_base] = module_counts.get(module_base, 0) + 1
        type_counts[type_base] = type_counts.get(type_base, 0) + 1
    return {
        field_id: (
            module_base if module_counts[module_base] == 1 else f"{module_base}_slot_{field_id}",
            type_base if type_counts[type_base] == 1 and type_base not in reserved_types else f"{type_base}Slot{field_id}",
        )
        for field_id, (module_base, type_base) in bases.items()
    }


def _rust_target(
    field: dict[str, Any],
    models: dict[int, dict[str, Any]],
    child_names: dict[int, tuple[str, str]],
    namespace_name: str | None,
    schema_name: str,
    scope: tuple[str, ...],
    locations: dict[int, tuple[str, ...]],
) -> str:
    """Render a typed scalar or a nominal child with its relationship's validation mode."""
    target_kind, target = _target(field)
    if target_kind == "Scalar":
        return {"Bool": "bool", "Int": "i64", "Str": "&'a str"}[str(target)]
    target_id = int(target)
    target_model = models.get(target_id)
    if target_model is None:
        msg = f"nominal field {field['id']} references missing model {target_id}"
        raise ValueError(msg)
    if str(target_model["path"][0]) != schema_name:
        location = locations.get(target_id)
        if location is None:
            msg = f"external nominal model {target_id} must be rendered before use"
            raise ValueError(msg)
        qualified = "super::" * len(scope) + "::".join(location)
    else:
        _, type_name = child_names[int(field["id"])]
        qualified = type_name if namespace_name is None else f"{namespace_name}::{type_name}"
    mode = "::data_views::RelaxedValidated" if field["relaxed"] else "Mode"
    return f"{qualified}<'a, {mode}>"


def _python_target_type(field: dict[str, Any], names: dict[int, str]) -> str:
    target_kind, target = _target(field)
    if target_kind == "Model" and field["relaxed"]:
        return "OpaqueData"
    return names[int(target)] if target_kind == "Model" else _python_scalar_type(target)


def _python_field_type(field: dict[str, Any], names: dict[int, str]) -> str:
    parts = [_python_target_type(field, names)]
    if not bool(field["required"]):
        parts.append("None")
    return " | ".join(parts)


def _python_visible_models(models: list[dict[str, Any]], by_parent: dict[int, list[dict[str, Any]]], root_model: int) -> list[dict[str, Any]]:
    """Expose the strict root graph, stopping before opaque relaxed payloads."""
    visible = {root_model}
    pending = [root_model]
    while pending:
        for field in by_parent.get(pending.pop(), []):
            target_kind, target = _target(field)
            if target_kind == "Model" and not field["relaxed"] and int(target) not in visible:
                visible.add(int(target))
                pending.append(int(target))
    return [model for model in models if int(model["id"]) in visible]


def _keyed_item_name(model: dict[str, Any], names: dict[int, str]) -> str:
    """Name the thin item wrapper carrying one list's primary-key guarantees."""
    return f"{names[int(model['id'])]}Item"


def _render_keyed_item_stubs(
    models: list[dict[str, Any]],
    by_parent: dict[int, list[dict[str, Any]]],
    names: dict[int, str],
    root_model: int,
) -> dict[str, str]:
    """Declare contextual key guarantees without changing the reusable item type's contract."""
    by_id = {int(model["id"]): model for model in models}
    output: dict[str, str] = {}
    for model in _python_visible_models(models, by_parent, root_model):
        primary_keys = _primary_key_fields(model, by_id, by_parent)
        if not primary_keys:
            continue
        item = next(field for field in by_parent[int(model["id"])] if _relation(field)[0] == "Item")
        if item["relaxed"]:
            msg = "Python primary-key list items cannot expose an opaque relaxed item body"
            raise ValueError(msg)
        qualified_name = _keyed_item_name(model, names)
        local_name = qualified_name.rsplit(".", 1)[-1]
        body = [f"class {local_name}({_python_target_type(item, names)}):\n"]
        for key in primary_keys:
            name = _field_names(by_parent[int(_target(item)[1])])[int(key["id"])]
            body.append(f"    @property\n    def {name}(self) -> {_python_target_type(key, names)}: ...\n")
        output[qualified_name] = "".join(body).rstrip()
    return output


def _nest_pyi_models(definitions: dict[str, str]) -> str:
    """
    Nest canonical declarations, creating namespace-only ancestors for partial references.

    An externally referenced subtree may be exposed without its enclosing data models.
    Such ancestors contain class names only; they do not promise properties or data access.
    Qualified annotations preserve reuse across roots and permit forward references in stubs.
    """
    children: dict[str, list[str]] = {}
    for qualified_name in definitions:
        parts = qualified_name.split(".")
        for index in range(len(parts)):
            parent = ".".join(parts[:index])
            name = ".".join(parts[: index + 1])
            siblings = children.setdefault(parent, [])
            if name not in siblings:
                siblings.append(name)

    def render(name: str, depth: int) -> str:
        declaration = definitions.get(name, f"class {name.rsplit('.', 1)[-1]}:")
        header, *body = declaration.splitlines()
        if header.endswith(": ..."):
            header = header.removesuffix(" ...")
        nested = children.get(name, [])
        if nested:
            body = [line for line in body if line.strip() != "..."]
        if not body and not nested:
            return f"{'    ' * depth}{header} ..."
        lines = [f"{'    ' * depth}{header}", *(f"{'    ' * depth}{line}" for line in body)]
        if nested:
            lines.extend(["", "\n\n".join(render(child, depth + 1) for child in nested)])
        return "\n".join(lines)

    return "\n\n".join(render(name, 0) for name in children.get("", []))


def _render_pyi_bases() -> str:
    """
    Describe native base types once, with generics for schema-specific item and key types.

    The collection base exposes only operations shared by positional and indexed lists.
    Positional models additionally satisfy Sequence through native ABC registration and inherit
    its indexing contract. Slices are typed as sequences without exposing their concrete container.
    """
    return '''_T_co = TypeVar("_T_co", covariant=True)
_K = TypeVar("_K")

class _Model:
    """Immutable, unhashable model with borrowed defaults for absent fields.

    Without a schema default, absent collections expose empty views and absent scalars return
    None. Explicit null stays None and suppresses fallback. Access never inserts host data.
    Equality compares backing contents of the same nominal type, not child accessor defaults.
    """
    def __bool__(self) -> bool:
        """Whether the backing collection has keys; child accessor defaults do not populate it."""
    def __eq__(self, other: object) -> bool:
        """Compare complete contents, ignoring dictionary key order but preserving list order and nulls."""
    def _is_defined(self, name: str) -> bool:
        """Whether host data supplies a non-null field; defaults are not supplied values.

        False, zero, and empty collections count as defined. Unknown names raise AttributeError.
        """
    def _is_default(self, name: str) -> bool:
        """Whether access uses a schema default or an implicit empty collection fallback.

        Supplied values, including null or values equal to defaults, return False. An absent
        scalar without a default also returns False. Unknown names raise AttributeError.
        """

class _Collection(Generic[_T_co]):
    """Immutable, unhashable collection; equality requires the same nominal type and stored item order."""
    def __len__(self) -> int: ...
    def __iter__(self) -> Iterator[_T_co]: ...
    def __reversed__(self) -> Iterator[_T_co]: ...
    def __eq__(self, other: object) -> bool: ...
    def count(self, value: object) -> int:
        """Count items equal to value; this searches values, not primary keys."""
    def index(self, value: object, start: int | None = None, stop: int | None = None) -> int:
        """Find the first equal item position in the bounded range; raise ValueError if absent."""

class _List(_Collection[_T_co], Sequence[_T_co]):
    """Positional collection; indexing, slicing, and membership follow the Sequence contract."""

class _IndexedList(_Collection[_T_co], Generic[_K, _T_co]):
    """Key-indexed collection, not a Sequence; iteration and positional searches operate on values."""
    def __contains__(self, key: _K) -> bool: ...
    def __getitem__(self, key: _K) -> _T_co: ...
    @overload
    def get(self, key: _K) -> _T_co | UndefinedType: ...
    @overload
    def get(self, key: _K, default: Any) -> _T_co | Any: ...
    def keys(self) -> Iterator[_K]: ...
    def values(self) -> Iterator[_T_co]: ...
    def items(self) -> Iterator[tuple[_K, _T_co]]: ...'''


def _render_dynamic_pyi_bases() -> str:
    """Describe selector groups without promising positional or indexed-list operations."""
    return '''

_D = TypeVar("_D")

class _DynamicEntry(Generic[_T_co]):
    """One concrete dynamic key and its typed, immutable value."""
    @property
    def key(self) -> str: ...
    @property
    def value(self) -> _T_co: ...

class _DynamicCollection(Generic[_T_co]):
    """Read-only key lookup with value iteration, grouped by one schema selector."""
    def __len__(self) -> int: ...
    def __contains__(self, key: str) -> bool: ...
    def __getitem__(self, key: str) -> _DynamicEntry[_T_co]: ...
    def __iter__(self) -> Iterator[_DynamicEntry[_T_co]]: ...
    @overload
    def get(self, key: str) -> _DynamicEntry[_T_co] | UndefinedType: ...
    @overload
    def get(self, key: str, default: _D) -> _DynamicEntry[_T_co] | _D: ...
    def keys(self) -> Iterator[str]: ...
    def values(self) -> Iterator[_DynamicEntry[_T_co]]: ...
    def items(self) -> Iterator[tuple[str, _DynamicEntry[_T_co]]]: ...'''


def _render_pyi(
    models: list[dict[str, Any]],
    fields: list[dict[str, Any]],
    names: dict[int, str],
    rust_root_name: str,
    root_model: int,
    root_modules: dict[str, str],
) -> dict[str, str]:
    """
    Render a stub-only package without changing native class identities or import paths.

    Root modules import referenced roots explicitly, so cross-schema reuse remains visible to
    type checkers. The initializer preserves the native module's public exports. These files
    describe one native module; their private implementation modules need no runtime loaders.
    """
    by_parent: dict[int, list[dict[str, Any]]] = {}
    for field in fields:
        by_parent.setdefault(int(field["parent"]), []).append(field)
    models_by_id = {int(model["id"]): model for model in models}
    header = (
        "# Copyright (c) 2026 Arista Networks, Inc.\n"
        "# Generated from the AVD schema. Do not edit by hand.\n"
        "# These stubs are the Python API documentation; there is no companion Python source.\n"
        "# ruff: noqa: PYI021\n"
    )
    definitions: dict[str, str] = {}
    for model in _python_visible_models(models, by_parent, root_model):
        model_id = int(model["id"])
        qualified_name = names[model_id]
        name = qualified_name.rsplit(".", 1)[-1]
        model_fields = by_parent.get(model_id, [])
        if model["kind"] == "Dict":
            body = [f"class {name}(_Model):\n"]
            static_fields = [field for field in model_fields if _relation(field)[0] == "Key"]
            if not static_fields:
                body.append("    ...\n")
            for field in static_fields:
                name = _field_names(model_fields)[int(field["id"])]
                body.append(f"    @property\n    def {name}(self) -> {_python_field_type(field, names)}: ...\n")
            dynamic_fields = [field for field in model_fields if _relation(field)[0] == "DynamicKey"]
            if dynamic_fields:
                body.append(f"    @property\n    def _dynamic_keys(self) -> {qualified_name}._DynamicKeys: ...\n")
                namespace = ["class _DynamicKeys:\n"]
                groups = set()
                for field in dynamic_fields:
                    group = _dynamic_group(field)
                    if group in groups:
                        msg = f"conflicting dynamic key group {qualified_name}.{group}"
                        raise ValueError(msg)
                    groups.add(group)
                    namespace.append(f"    @property\n    def {group}(self) -> _DynamicCollection[{_python_target_type(field, names)}]: ...\n")
                definitions[f"{qualified_name}._DynamicKeys"] = "".join(namespace).rstrip()
            definitions[qualified_name] = "".join(body).rstrip()
            continue
        item = next((field for field in model_fields if _relation(field)[0] == "Item"), None)
        base_item_type = _python_target_type(item, names) if item is not None else "Any"
        primary_key_fields = _primary_key_fields(model, models_by_id, by_parent)
        if primary_key_fields:
            base_item_type = _keyed_item_name(model, names)
        item_type = base_item_type if primary_key_fields or (item is not None and item["required"]) else f"{base_item_type} | None"
        if not model["indexed"]:
            definitions[qualified_name] = f"class {name}(_List[{item_type}]): ..."
            continue
        if len(primary_key_fields) != 1:
            msg = f"composite primary keys are not supported yet for model {model_id}"
            raise ValueError(msg)
        primary_key = primary_key_fields[0]
        primary_key_type = _python_target_type(primary_key, names)
        definitions[qualified_name] = f"class {name}(_IndexedList[{primary_key_type}, {item_type}]): ..."
    definitions.update(_render_keyed_item_stubs(models, by_parent, names, root_model))
    return _render_pyi_package(definitions, names[root_model], rust_root_name, root_modules, header)


def _render_pyi_package(definitions: dict[str, str], root_name: str, rust_root_name: str, root_modules: dict[str, str], header: str) -> dict[str, str]:
    """Partition complete nested roots and shared native contracts into independent files."""
    modules = list(root_modules.values())
    if len(set(modules)) != len(modules) or any(module in {"_base", "__init__"} for module in modules):
        msg = "Python root module names must be distinct and cannot be _base or __init__"
        raise ValueError(msg)
    dynamic_bases = _render_dynamic_pyi_bases() if any(name.endswith("._DynamicKeys") for name in definitions) else ""
    output = {
        "_base.pyi": header
        + "from collections.abc import Iterator, Sequence\n"
        + "from typing import Any, Generic, TypeVar, overload\n\n"
        + "from pyavd._utils.undefined import UndefinedType\n\n"
        + _render_pyi_bases()
        + dynamic_bases
        + "\n"
    }
    initializer = [header, "from pathlib import Path\n\n"]
    for root, module in root_modules.items():
        root_definitions = {name: declaration for name, declaration in definitions.items() if name.split(".", 1)[0] == root}
        if not root_definitions:
            continue
        body = _nest_pyi_models(root_definitions)
        used_names = {node.id for node in ast.walk(ast.parse(body)) if isinstance(node, ast.Name)}
        imports = []
        if "Any" in used_names:
            imports.append("from typing import Any\n")
        if "OpaqueData" in used_names:
            imports.append("from pyavd._rust import OpaqueData\n")
        bases = sorted(used_names & {"_Model", "_List", "_IndexedList", "_DynamicCollection"})
        if bases:
            imports.append(f"from ._base import {', '.join(bases)}\n")
        for other_root, other_module in root_modules.items():
            if other_root != root and other_root in used_names:
                imports.append(f"from .{other_module} import {other_root}\n")
        output[f"{module}.pyi"] = header + "".join(imports) + "\n\n" + body + "\n"
        initializer.append(f"from .{module} import {root} as {root}\n")
    initializer.extend(
        [
            "\n\n",
            f"def open_{_rust_module_identifier(rust_root_name)}(archive: Path, schema_archive: Path) -> {root_name}: ...\n",
        ]
    )
    output["__init__.pyi"] = "".join(initializer)
    return output


__all__ = ["generate_data_views"]
