#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.10"
# dependencies = []
# ///
"""Check a tutor knowledge graph after Claude writes or edits it.

Runs as a PostToolUse hook. Reads the hook input on stdin. Ignores every file
that is not a .json file under a .tutor folder. Exit code 2 sends the errors
back to Claude, which must fix the file.

The schema is references/knowledge-graph.schema.json. This script checks the
JSON Schema keywords that the schema uses, so it needs only the standard library.
"""

import json
import re
import sys
from pathlib import Path

SCHEMA = Path(__file__).resolve().parent.parent / "references" / "knowledge-graph.schema.json"
TYPES = {
    "object": dict,
    "array": list,
    "string": str,
    "boolean": bool,
    "integer": int,
    "number": (int, float),
    "null": type(None),
}


def validate(value, schema, root, path, errors):
    if "$ref" in schema:
        node = root
        for part in schema["$ref"].lstrip("#/").split("/"):
            node = node[part]
        schema = node
    where = path or "(root)"

    if "type" in schema:
        kinds = schema["type"] if isinstance(schema["type"], list) else [schema["type"]]
        ok = any(
            isinstance(value, TYPES[k]) and not (k in ("integer", "number") and isinstance(value, bool))
            for k in kinds
        )
        if not ok:
            errors.append(f"{where}: must be {' or '.join(kinds)}")
            return
    if "const" in schema and value != schema["const"]:
        errors.append(f"{where}: must be {json.dumps(schema['const'])}")
    if "enum" in schema and value not in schema["enum"]:
        errors.append(f"{where}: must be one of {json.dumps(schema['enum'])}")

    if isinstance(value, str):
        if "minLength" in schema and len(value) < schema["minLength"]:
            errors.append(f"{where}: must not be empty")
        if "pattern" in schema and not re.search(schema["pattern"], value):
            errors.append(f"{where}: {json.dumps(value)} does not match {schema['pattern']}")

    if isinstance(value, list):
        if "minItems" in schema and len(value) < schema["minItems"]:
            errors.append(f"{where}: needs at least {schema['minItems']} item(s)")
        if "maxItems" in schema and len(value) > schema["maxItems"]:
            errors.append(f"{where}: allows at most {schema['maxItems']} item(s)")
        if schema.get("uniqueItems") and len({json.dumps(v, sort_keys=True) for v in value}) < len(value):
            errors.append(f"{where}: items must be unique")
        if "items" in schema:
            for i, item in enumerate(value):
                validate(item, schema["items"], root, f"{path}[{i}]", errors)

    if isinstance(value, dict):
        for key in schema.get("required", []):
            if key not in value:
                errors.append(f"{where}: missing {json.dumps(key)}")
        props = schema.get("properties", {})
        extra = schema.get("additionalProperties", True)
        names = schema.get("propertyNames")
        for key, item in value.items():
            child = f"{path}.{key}" if path else key
            if names:
                validate(key, names, root, f"{child} (key)", errors)
            if key in props:
                validate(item, props[key], root, child, errors)
            elif extra is False:
                errors.append(f"{where}: unknown field {json.dumps(key)}")
            elif isinstance(extra, dict):
                validate(item, extra, root, child, errors)


def dangling_routes(doc):
    graph = doc.get("graph", {})
    nodes = graph.get("nodes", {})
    missing = set()
    for route in graph.get("hyperedges", []):
        for claim in route.get("target", []) + route.get("source", []):
            if ":" not in claim and claim not in nodes:
                missing.add(claim)
    return sorted(missing)


def main():
    hook = json.load(sys.stdin)
    file = Path(hook.get("tool_input", {}).get("file_path", ""))
    if file.suffix != ".json" or ".tutor" not in file.parts or not file.is_file():
        return 0

    try:
        doc = json.loads(file.read_text(encoding="utf-8"))
    except json.JSONDecodeError as err:
        errors = [f"not valid JSON: {err}"]
    else:
        schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
        errors = []
        validate(doc, schema, schema, "", errors)
        if not errors:
            missing = dangling_routes(doc)
            if missing:
                errors.append("routes name claims that are not nodes in this graph: " + ", ".join(missing))

    if not errors:
        return 0
    print(f"The knowledge graph {file} is not valid. Fix it before you continue.", file=sys.stderr)
    for error in errors[:20]:
        print(f"- {error}", file=sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(main())
