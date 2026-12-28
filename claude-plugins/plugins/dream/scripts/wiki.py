#!/usr/bin/env -S python3 -B
"""Create the dream data directory, and build the wiki index."""

import argparse
import re
import subprocess
from pathlib import Path

from store import DATA_OPTION, fail, open_store, write_atomic

INDEX_HEAD = """---
okf_version: "0.3"
title: Session patterns
description: Recurring workflows and mistakes found in Claude Code sessions. Use it to propose skills, hooks and CLAUDE.md rules.
---
"""


def is_private(url):
    match = re.search(r"github\.com[:/]([\w.-]+/[\w.-]+?)(\.git)?$", url)
    if not match:
        return False
    cmd = ["gh", "api", f"repos/{match.group(1)}", "--jq", ".private"]
    try:
        return subprocess.run(cmd, capture_output=True, text=True, timeout=60).stdout.strip() == "true"
    except (OSError, subprocess.TimeoutExpired):
        return False


def check_server(store, url):
    """Permit a server only if no session of another project can go there."""
    if not store.projects():
        fail(
            f"{store.root} is in a repository that pushes to a server. Use a different data directory, "
            f"or list the folders that dream can read in {store.projects_path}, one on each line."
        )
    if any(not store.registered(row["cwd"]) for row in store.sessions().values()):
        fail(f"{store.sessions_path} has sessions that are not in {store.projects_path}. Use a new data directory.")
    if not is_private(url):
        fail(f"cannot confirm with gh that {url} is a private GitHub repository. Use a different data directory.")


def cmd_init(store, args):
    if store.root.is_relative_to(Path("~/.claude").expanduser().resolve()):
        fail("Claude Code protects files in ~/.claude from edits. Use a different data directory.")
    enclosing = store.root
    while not enclosing.exists():
        enclosing = enclosing.parent
    git = ["git", "-C", enclosing, "remote", "-v"]
    for line in subprocess.run(git, capture_output=True, text=True).stdout.splitlines():
        url = line.split()[1]
        if "://" in url and not url.startswith("file://") or re.match(r"[\w.-]+@[\w.-]+:", url):
            check_server(store, url)
    store.wiki.mkdir(parents=True, exist_ok=True)
    store.drafts.mkdir(exist_ok=True)
    for path, text in (
        (store.wiki / "index.md", INDEX_HEAD),
        (store.wiki / "log.md", "# Wiki log\n"),
        (store.sessions_path, ""),
        (store.proposals_path, ""),
    ):
        if not path.exists():
            path.write_text(text)
    print(store.root)


def cmd_index(store, args):
    """Build the index from page descriptions, so that the two cannot disagree."""
    problems, groups, ids = [], {}, {}
    for path, meta in store.pages():
        for key in ("type", "title", "description", "status"):
            if not meta.get(key):
                problems.append(f"{path}: {key} is missing")
        if meta.get("status") not in ("draft", "stable", "deprecated"):
            problems.append(f"{path}: status must be draft, stable or deprecated")
        pattern = meta.get("x-dream-pattern-id")
        if meta.get("type") in ("pattern", "failure") and not pattern:
            problems.append(f"{path}: x-dream-pattern-id is missing")
        if pattern and meta.get("status") != "deprecated":
            if pattern in ids:
                problems.append(f"{path}: pattern id {pattern} is also in {ids[pattern]}")
            ids[pattern] = path
        if meta.get("status") != "deprecated":
            groups.setdefault(str(path.parent), []).append(
                f"* [{meta.get('title')}]({path}) - ({meta.get('status')}) {meta.get('description')}"
            )
    target = store.wiki / "index.md"
    head = re.match(r"---\n.*?\n---\n", target.read_text(), re.S)
    body = "".join(f"\n# {name}\n\n" + "\n".join(lines) + "\n" for name, lines in sorted(groups.items()))
    write_atomic(target, (head.group(0) if head else INDEX_HEAD) + body)
    print(f"{sum(map(len, groups.values()))} pages in the index")
    if problems:
        fail("fix these pages:\n" + "\n".join(problems))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    p = sub.add_parser("init", parents=[DATA_OPTION], help="create the data directory and print its path")
    p.set_defaults(run=cmd_init)
    p = sub.add_parser("index", parents=[DATA_OPTION], help="check the pages and build index.md")
    p.set_defaults(run=cmd_index)
    args = parser.parse_args()
    args.run(open_store(args), args)


if __name__ == "__main__":
    main()
