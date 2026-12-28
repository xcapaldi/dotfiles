"""Read and write the dream data directory. This module has no rules about sessions, pages or proposals."""

import argparse
import json
import os
import re
import sys
import tempfile
from datetime import datetime, timezone
from pathlib import Path

DATA_OPTION = argparse.ArgumentParser(add_help=False)
DATA_OPTION.add_argument("--data", required=True, help="data directory")


def fail(message):
    sys.exit(f"dream: {message}")


def now():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def read_jsonl(path):
    if not path.exists():
        return []
    return [json.loads(line) for line in path.read_text().splitlines() if line.strip()]


def frontmatter(text):
    """Read only the top-level scalar keys, so that the script does not need a YAML package."""
    match = re.match(r"---\n(.*?)\n---\n", text, re.S)
    meta = {}
    for line in match.group(1).splitlines() if match else []:
        key, sep, value = line.partition(":")
        if sep and not line[0].isspace():
            meta[key] = value.strip().strip("\"'")
    return meta


def write_atomic(path, text):
    fd, tmp = tempfile.mkstemp(dir=path.parent, prefix=f".{path.name}.")
    with os.fdopen(fd, "w") as f:
        f.write(text)
    os.replace(tmp, path)


def write_jsonl(path, rows):
    write_atomic(path, "".join(json.dumps(row, ensure_ascii=False) + "\n" for row in rows))


class Store:
    def __init__(self, root):
        self.root = root
        self.sessions_path = root / "sessions.jsonl"
        self.proposals_path = root / "proposals.jsonl"
        self.wiki = root / "wiki"
        self.drafts = root / "drafts"
        self.projects_path = root / "projects.txt"

    def projects(self):
        """Return the registered folders. An empty list means that dream reads all projects."""
        lines = self.projects_path.read_text().splitlines() if self.projects_path.exists() else []
        folders = [Path(line.strip()).expanduser() for line in lines if line.strip() and not line.startswith("#")]
        for folder in folders:
            if not folder.is_absolute():
                fail(f"{self.projects_path}: {folder} must be an absolute path or start with ~")
        return [folder.resolve() for folder in folders]

    def registered(self, cwd):
        folders = self.projects()
        return not folders or bool(cwd) and any(Path(cwd).is_relative_to(folder) for folder in folders)

    def sessions(self):
        return {row["session_id"]: row for row in read_jsonl(self.sessions_path)}

    def save_sessions(self, rows):
        write_jsonl(self.sessions_path, sorted(rows.values(), key=lambda r: r["started_at"]))

    def proposals(self):
        return read_jsonl(self.proposals_path)

    def pages(self):
        pages = []
        for path in sorted(self.wiki.rglob("*.md")):
            if path.name in ("index.md", "log.md"):
                continue
            pages.append((path.relative_to(self.wiki), frontmatter(path.read_text())))
        return pages


def open_store(args):
    if not args.data.strip() or "${" in args.data:
        fail("the data directory is not set. Set data_dir in the plugin configuration.")
    store = Store(Path(args.data).expanduser().resolve())
    if args.command != "init" and not store.sessions_path.exists():
        fail(f"{store.root} is not ready. Run wiki.py init first.")
    return store
