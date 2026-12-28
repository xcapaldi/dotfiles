#!/usr/bin/env -S python3 -B
"""Read Claude Code transcripts and run reports, and keep sessions.jsonl. Only this script knows their formats."""

import argparse
import json
import os
import re
import subprocess
from collections import Counter
from datetime import datetime, timedelta, timezone
from functools import lru_cache
from pathlib import Path

from store import DATA_OPTION, fail, frontmatter, now, open_store

PROJECTS = Path(os.environ.get("DREAM_PROJECTS", "~/.claude/projects")).expanduser()
PR_URL = re.compile(r"https://github\.com/[\w.-]+/[\w.-]+/pull/\d+")
PR_CREATE = re.compile(r"\bgh\s+(pr\s+create|stack\s+submit)\b")
COMMAND = re.compile(r"<command-name>/?([^<\s]+)")
REMINDER = re.compile(r"<system-reminder>.*?</system-reminder>", re.S)
REJECTED = "user doesn't want to proceed"
INTERRUPTED = "[Request interrupted by user"
SECRETS = re.compile(
    r"gh[pousr]_\w{20,}|github_pat_\w{20,}|xox[a-z]-[\w-]{10,}|AKIA[0-9A-Z]{16}|sk-[\w-]{20,}"
    r"|eyJ[\w-]{10,}\.[\w-]{10,}\.[\w-]*|(?<=Bearer )[\w.~+/-]{16,}"
    r"|-----BEGIN [A-Z ]*PRIVATE KEY-----.*?(?:-----END [A-Z ]*PRIVATE KEY-----|$)",
    re.S,
)
PAGE_LIMIT = 24000
SESSION_PROMPTS = 100
BATCH_PROMPTS = 200


def parse_time(value):
    return datetime.fromisoformat(value.replace("Z", "+00:00"))


def run(*cmd):
    try:
        out = subprocess.run(cmd, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return None
    return out.stdout.strip() if out.returncode == 0 else None


def clip(text, size):
    text = SECRETS.sub("[REDACTED]", text.strip())
    return text if len(text) <= size else text[:size] + " [...]"


def block_text(content):
    if isinstance(content, str):
        return content
    return "\n".join(b.get("text", "") for b in content or [] if isinstance(b, dict) and b.get("type") == "text")


def is_human(event, text):
    if event.get("isMeta") or event.get("isSidechain") or event.get("isCompactSummary"):
        return False
    origin = event.get("origin")
    if isinstance(origin, dict):
        return origin.get("kind") == "human"
    return not event.get("promptSource") and not text.startswith("<")


def transcripts():
    """Group files by session, because a session that changes directory can leave more than one file."""
    groups = {}
    for path in PROJECTS.glob("*/*.jsonl"):
        groups.setdefault(path.stem, []).append(path)
    return groups


def events(paths):
    seen = set()
    for path in sorted(paths, key=lambda p: p.stat().st_mtime):
        with open(path, errors="replace") as f:
            for line in f:
                try:
                    event = json.loads(line)
                except ValueError:
                    continue
                uid = event.get("uuid")
                if uid and uid in seen:
                    continue
                seen.add(uid)
                yield event


@lru_cache(maxsize=None)
def repo_of(cwd):
    path = Path(cwd.split("/.claude/worktrees/")[0])
    while not path.exists() and path != path.parent:
        path = path.parent
    url = run("git", "-C", str(path), "remote", "get-url", "origin")
    if url:
        return "/".join(re.split(r"[/:]", url.removesuffix(".git"))[-2:])
    root = run("git", "-C", str(path), "rev-parse", "--show-toplevel")
    return Path(root).name if root else None


@lru_cache(maxsize=None)
def root_of(cwd):
    return run("git", "-C", cwd, "rev-parse", "--show-toplevel")


def repo_paths(rows):
    """Return the newest local path of each repository."""
    paths = {}
    for r in sorted(rows, key=lambda r: r["ended_at"]):
        if r["cwd"] and root_of(r["cwd"]) and repo_of(r["cwd"]) == r["repo"]:
            paths[r["repo"]] = root_of(r["cwd"])
    return paths


def reports(store, rows):
    """Return a row for each run report in the known repositories, the registered folders and the current directory."""
    found = {}
    roots = {*repo_paths(rows).values(), root_of(str(Path.cwd()))} - {None}
    for folder in store.projects():
        roots.update(str(path.parent) for path in [folder / ".git", *folder.glob("*/.git")] if path.exists())
    for root in sorted(filter(store.registered, roots)):
        for path in sorted(Path(root, "runs").glob("*.md")):
            meta = frontmatter(path.read_text(errors="replace"))
            if meta.get("type") != "run-report":
                continue
            try:
                at = parse_time(meta.get("at", "")).astimezone(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
            except ValueError:
                print(f"skipped {path}: `at` must be a time, for example 2026-01-31T09:00:00Z")
                continue
            found[f"report:{repo_of(root)}/{path.stem}"] = {
                "cwd": root,
                "repo": repo_of(root),
                "report": str(path),
                "started_at": at,
                "ended_at": at,
                "prompts": 1,
                "interrupts": 0,
                "rejections": 0,
                "skills": {},
                "commands": [],
                "prs": [],
            }
    return found


def parse(paths):
    """Return a session summary and its timeline. The timeline holds human prompts and the events around them."""
    tools, cwds, linked, created = {}, Counter(), {}, set()
    skills, commands, timeline, times = [], [], [], []
    interrupts = rejections = prompts = 0
    last_text, sdk = "", False
    for event in events(paths):
        kind = event.get("type")
        if event.get("timestamp"):
            times.append(event["timestamp"])
        if event.get("cwd"):
            cwds[event["cwd"]] += 1
        if str(event.get("entrypoint", "")).startswith("sdk"):
            sdk = True
        if kind == "pr-link":
            linked[event["prUrl"]] = event.get("prRepository")
        elif kind == "assistant" and not event.get("isSidechain"):
            content = event["message"].get("content")
            last_text = block_text(content) or last_text
            for block in content if isinstance(content, list) else []:
                if block.get("type") != "tool_use":
                    continue
                tools[block["id"]] = block
                if block["name"] == "Skill":
                    name = block["input"].get("skill", "")
                    skills.append(name)
                    timeline.append(("skill", prompts, name))
        elif kind == "user":
            content = event["message"].get("content")
            for block in content if isinstance(content, list) else []:
                if block.get("type") != "tool_result":
                    continue
                tool = tools.get(block.get("tool_use_id"), {})
                body = block.get("content")
                body = body if isinstance(body, str) else json.dumps(body)
                if block.get("is_error") and REJECTED in body and tool.get("name") != "AskUserQuestion":
                    rejections += 1
                    call = f"{tool.get('name')} {json.dumps(tool.get('input'))}"
                    timeline.append(("rejected", prompts, f"{clip(call, 300)}\n{clip(body, 600)}"))
                if PR_CREATE.search(str(tool.get("input", {}).get("command", ""))):
                    created.update(PR_URL.findall(body))
            text = REMINDER.sub("", block_text(content)).strip()
            command = COMMAND.search(text)
            if command:
                commands.append(command.group(1))
            elif text.startswith(INTERRUPTED):
                interrupts += 1
                timeline.append(("interrupted", prompts, ""))
            elif text and is_human(event, text):
                prompts += 1
                timeline.append(("prompt", prompts, (event.get("timestamp"), last_text, text)))
                last_text = ""
    if sdk or not prompts or (commands and commands[0].startswith("dream:") and prompts < 2):
        return None, timeline
    repos = Counter()
    for cwd, count in cwds.items():
        if repo_of(cwd):
            repos[repo_of(cwd)] += count
    pr_repos = [url.split("/")[3] + "/" + url.split("/")[4] for url in created]
    return {
        "cwd": cwds.most_common(1)[0][0].split("/.claude/worktrees/")[0] if cwds else None,
        "repo": repos.most_common(1)[0][0] if repos else (pr_repos[0] if pr_repos else None),
        "started_at": min(times),
        "ended_at": max(times),
        "prompts": prompts,
        "interrupts": interrupts,
        "rejections": rejections,
        "skills": dict(Counter(skills)),
        "commands": sorted(set(commands)),
        "prs": [{"url": u, "role": "created" if u in created else "linked"} for u in sorted(created | set(linked))],
    }, timeline


def fill_moved_repos(rows):
    """Match a repository that moved to a different parent directory by its directory name."""
    names = {Path(r["cwd"]).name: r["repo"] for r in rows if r["cwd"] and r["repo"] and repo_of(r["cwd"])}
    for r in rows:
        if r["cwd"] and not r["repo"] and not Path(r["cwd"]).exists():
            r["repo"] = names.get(Path(r["cwd"]).name)


def pr_state(url):
    out = run("gh", "pr", "view", url, "--json", "state,closedAt,reviews")
    if not out:
        return {}
    data = json.loads(out)
    return {
        "state": data["state"].lower(),
        "closed_at": data.get("closedAt"),
        "changes_requested": sum(r["state"] == "CHANGES_REQUESTED" for r in data["reviews"]),
    }


def cmd_score(store, args):
    rows = store.sessions()
    cutoff = datetime.now().timestamp() - args.days * 86400
    summaries = {}
    for session_id, paths in transcripts().items():
        if max(p.stat().st_mtime for p in paths) < cutoff:
            continue
        summary, _ = parse(paths)
        if summary and store.registered(summary["cwd"]):
            summaries[session_id] = summary
    summaries.update(reports(store, [*rows.values(), *summaries.values()]))
    added = updated = 0
    for session_id, summary in summaries.items():
        old = rows.get(session_id)
        known = {pr["url"]: pr for pr in old["prs"]} if old else {}
        summary["prs"] = [{**known.get(pr["url"], {}), **pr} for pr in summary["prs"]]
        keep = {k: old[k] for k in ("learned_at", "learned_prompts", "corrections")} if old else {}
        rows[session_id] = {
            "session_id": session_id,
            **summary,
            "learned_at": None,
            "learned_prompts": 0,
            "corrections": None,
            **keep,
        }
        added += not old
        updated += bool(old)
    fill_moved_repos(rows.values())
    states = {}
    if not args.no_gh:
        for row in rows.values():
            for pr in row["prs"]:
                if pr["role"] == "created" and pr.get("state") in (None, "open"):
                    if pr["url"] not in states:
                        states[pr["url"]] = pr_state(pr["url"])
                    pr.update(states[pr["url"]])
    store.save_sessions(rows)
    failed = sum(not s for s in states.values())
    print(f"{added} added, {updated} updated, {len(states)} PRs checked, {failed} PR checks failed")


def waiting(store, repo=None):
    rows = store.sessions().values()
    if repo:
        rows = [r for r in rows if r["repo"] and repo in (r["repo"], r["repo"].split("/")[-1])]
        if not rows:
            fail(f"no session or report from repository {repo}")
    recent = datetime.now(timezone.utc) - timedelta(hours=1)
    rows = [
        r
        for r in rows
        if r["prompts"] > r["learned_prompts"] and (r.get("report") or parse_time(r["ended_at"]) < recent)
    ]
    return sorted(rows, key=lambda r: r["ended_at"])


def cmd_next(store, args):
    """Print one batch, oldest first, because Claude Code deletes old transcripts."""
    rows, batch, size = waiting(store, args.repo), [], 0
    for r in rows:
        left = r["prompts"] - r["learned_prompts"]
        if batch and size + min(left, SESSION_PROMPTS) > BATCH_PROMPTS:
            break
        batch.append(r)
        size += min(left, SESSION_PROMPTS)
    for r in batch:
        prs = Counter(pr.get("state", "unknown") for pr in r["prs"] if pr["role"] == "created")
        print(
            f"{r['session_id']} {r['started_at'][:10]} repo={r['repo']} prompts={r['prompts']}"
            f" learned={r['learned_prompts']} rejections={r['rejections']} interrupts={r['interrupts']}"
            f" skills={','.join(r['skills']) or '-'} prs={dict(prs) or '-'}"
        )
    left = sum(r["prompts"] - r["learned_prompts"] for r in rows)
    print(f"batch: {len(batch)} sessions. waiting: {len(rows)} sessions, {left} prompts")


def cmd_repos(store, args):
    rows = store.sessions().values()
    paths, counts = repo_paths(rows), Counter(r["repo"] for r in rows)
    for repo, count in counts.most_common():
        if repo:
            print(f"{repo} sessions={count} path={paths.get(repo, 'unknown')}")


def cmd_show(store, args):
    row = store.sessions().get(args.session) or fail(f"unknown session {args.session}")
    if row.get("report"):
        path = Path(row["report"])
        if not path.exists():
            fail("the report no longer exists")
        print(clip(path.read_text(errors="replace"), PAGE_LIMIT))
        return
    paths = transcripts().get(args.session) or fail("the transcript no longer exists")
    start = args.start if args.start is not None else row["learned_prompts"] + 1
    size = 0
    for kind, n, value in parse(paths)[1]:
        if n < start or n > row["prompts"]:
            continue
        if kind == "prompt":
            at, before, text = value
            entry = f"\n## [{n}] {at}\n"
            if before:
                entry += f"CLAUDE: {clip(before, 500)}\n"
            entry += f"USER: {clip(text, 1500)}\n"
        else:
            entry = f"{kind.upper()}: {value}\n"
        size += len(entry)
        if size > PAGE_LIMIT and n > start and kind == "prompt":
            print(f"\nmore: --start {n}")
            return
        print(entry, end="")


def cmd_learned(store, args):
    rows = store.sessions()
    row = rows.get(args.session) or fail(f"unknown session {args.session}")
    row.update(
        learned_at=now(),
        learned_prompts=min(args.through or row["prompts"], row["prompts"]),
        corrections=(row["corrections"] or 0) + args.corrections,
    )
    store.save_sessions(rows)
    print(f"learned {args.session}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    p = sub.add_parser("score", parents=[DATA_OPTION], help="update sessions.jsonl from transcripts and run reports")
    p.add_argument("--days", type=int, default=30)
    p.add_argument("--no-gh", action="store_true", help="do not check pull requests")
    p.set_defaults(run=cmd_score)
    p = sub.add_parser("next", parents=[DATA_OPTION], help="list the next batch that the wiki does not cover")
    p.add_argument("--repo", help="only this repository, as owner/name or name")
    p.set_defaults(run=cmd_next)
    p = sub.add_parser("repos", parents=[DATA_OPTION], help="list repositories and their local paths")
    p.set_defaults(run=cmd_repos)
    p = sub.add_parser("show", parents=[DATA_OPTION], help="print the prompts of one session, or one run report")
    p.add_argument("session")
    p.add_argument("--start", type=int, help="first prompt number")
    p.set_defaults(run=cmd_show)
    p = sub.add_parser("learned", parents=[DATA_OPTION], help="mark one session as covered by the wiki")
    p.add_argument("session")
    p.add_argument("--corrections", type=int, required=True)
    p.add_argument("--through", type=int, help="last prompt number that was read, if not all")
    p.set_defaults(run=cmd_learned)
    args = parser.parse_args()
    args.run(open_store(args), args)


if __name__ == "__main__":
    main()
