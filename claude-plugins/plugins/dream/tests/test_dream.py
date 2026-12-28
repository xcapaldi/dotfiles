import json
import os
import subprocess
import sys
import tempfile
import unittest
from datetime import datetime, timezone
from pathlib import Path

SCRIPTS = Path(__file__).parent.parent / "scripts"
HUMAN = {"kind": "human"}
PAGE = """---
type: failure
title: Title
description: "Problem: cause and fix."
status: stable
x-dream-pattern-id: slow-tests
---
Body
"""


def now():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def user(text, at="2026-01-01T00:00:00Z", **extra):
    return {"type": "user", "timestamp": at, "origin": HUMAN, "message": {"content": text}, **extra}


def tool(tool_id, name, **args):
    return {
        "type": "assistant",
        "message": {"content": [{"type": "tool_use", "id": tool_id, "name": name, "input": args}]},
    }


def result(tool_id, text, error=False):
    block = {"type": "tool_result", "tool_use_id": tool_id, "content": text, "is_error": error}
    return {"type": "user", "message": {"content": [block]}}


class DreamTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name).resolve()
        self.data = self.root / "data"
        self.projects = self.root / "projects"
        self.run_script("wiki", "init")

    def run_script(self, script, *args, ok=True):
        env = {**os.environ, "DREAM_PROJECTS": str(self.projects)}
        out = subprocess.run(
            [sys.executable, "-B", SCRIPTS / f"{script}.py", *map(str, args), "--data", self.data],
            capture_output=True,
            text=True,
            env=env,
        )
        self.assertEqual(out.returncode == 0, ok, out.stdout + out.stderr)
        return out.stdout + out.stderr

    def session(self, name, *events, folder="p"):
        path = self.projects / folder / f"{name}.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("\n".join(json.dumps(e) for e in events))

    def score(self):
        self.run_script("sessions", "score", "--no-gh")
        return {r["session_id"]: r for r in map(json.loads, (self.data / "sessions.jsonl").read_text().splitlines())}

    def propose(self, name, evidence, ok=True, **extra):
        draft = self.data / "drafts" / name
        draft.mkdir()
        (draft / "SKILL.md").write_text("content")
        proposal = {
            "title": "t",
            "kind": "skill",
            "scope": "general",
            "target": "x",
            "why": "w",
            "pattern_ids": ["slow-tests"],
            "evidence": evidence,
            **extra,
        }
        (draft / "proposal.json").write_text(json.dumps(proposal))
        return self.run_script("proposals", "propose", draft, ok=ok)

    def ready(self, count=6):
        for i in range(count):
            self.session(f"s{i}", user("hello"))
        self.score()
        (self.data / "wiki" / "slow-tests.md").write_text(PAGE)

    def test_counts_only_human_signals(self):
        self.session(
            "a",
            user("first"),
            user("meta", isMeta=True),
            user("note", origin={"kind": "task-notification"}),
            user("summary", origin=None, isCompactSummary=True),
            user("<command-name>/tidy</command-name>"),
            user("[Request interrupted by user]", origin=None),
            tool("1", "Bash", command="rm x"),
            result("1", "The user doesn't want to proceed with this tool use.", error=True),
            tool("2", "Bash", command="ls"),
            result("2", "denied by the Claude Code auto mode classifier", error=True),
            tool("3", "Skill", skill="commit"),
            user("second"),
        )
        row = self.score()["a"]
        self.assertEqual((row["prompts"], row["interrupts"], row["rejections"]), (2, 1, 1))
        self.assertEqual((row["skills"], row["commands"]), ({"commit": 1}, ["tidy"]))

    def test_pull_request_role(self):
        made, seen = "https://github.com/o/r/pull/1", "https://github.com/o/r/pull/2"
        self.session(
            "a",
            user("go"),
            tool("1", "Bash", command="git push && gh pr create --draft"),
            result("1", made),
            {"type": "pr-link", "prUrl": made, "prRepository": "o/r"},
            {"type": "pr-link", "prUrl": seen, "prRepository": "o/r"},
        )
        row = self.score()["a"]
        self.assertEqual({p["url"]: p["role"] for p in row["prs"]}, {made: "created", seen: "linked"})
        self.assertEqual(row["repo"], "o/r")

    def test_skips_headless_sessions(self):
        self.session("a", user("go", entrypoint="sdk-cli"))
        self.assertEqual(self.score(), {})

    def test_session_in_two_directories_counts_once(self):
        first = user("one", uuid="u1")
        self.session("a", first)
        self.session("a", first, user("two", uuid="u2"), folder="q")
        self.assertEqual(self.score()["a"]["prompts"], 2)

    def test_learned_survives_a_new_score_and_new_prompts_wait(self):
        self.session("a", user("one"))
        self.score()
        self.run_script("sessions", "learned", "a", "--corrections", 1)
        self.assertIn("waiting: 0 sessions", self.run_script("sessions", "next"))
        self.session("a", user("one"), user("two"))
        self.assertEqual(self.score()["a"]["corrections"], 1)
        self.assertIn("waiting: 1 sessions, 1 prompts", self.run_script("sessions", "next"))
        shown = self.run_script("sessions", "show", "a")
        self.assertIn("USER: two", shown)
        self.assertNotIn("USER: one", shown)

    def test_next_gives_the_oldest_batch(self):
        for i in (2, 0, 1):
            self.session(f"s{i}", *[user("x", at=f"2026-01-0{i + 1}T00:00:00Z")] * 90)
        self.score()
        shown = self.run_script("sessions", "next")
        self.assertIn("batch: 2 sessions. waiting: 3 sessions, 270 prompts", shown)
        self.assertTrue(shown.startswith("s0"))
        self.assertNotIn("s2 ", shown)

    def repository(self, name):
        repo = self.root / name
        subprocess.run(["git", "init", "-q", repo], check=True)
        subprocess.run(["git", "-C", repo, "remote", "add", "origin", f"git@example.com:o/{name}.git"], check=True)
        return repo

    def report(self, repo, name, head='type: run-report\nat: "2026-01-02T09:00:00Z"', body="The jump test failed."):
        path = repo / "runs" / f"{name}.md"
        path.parent.mkdir(exist_ok=True)
        path.write_text(f"---\n{head}\n---\n{body}\n")

    def test_next_filters_by_repository(self):
        for name in ("one", "two"):
            self.session(name, user("hello", cwd=str(self.repository(name))))
        self.score()
        for value in ("one", "o/one"):
            shown = self.run_script("sessions", "next", "--repo", value)
            self.assertIn("repo=o/one", shown)
            self.assertIn("waiting: 1 sessions", shown)
        self.assertIn("waiting: 2 sessions", self.run_script("sessions", "next"))
        self.assertIn("no session or report", self.run_script("sessions", "next", "--repo", "three", ok=False))

    def test_run_report_is_learned_once_and_is_evidence(self):
        repo = self.repository("one")
        self.session("a", user("hello", cwd=str(repo)))
        self.report(repo, "r1", body="The jump test failed. ghp_" + "a" * 36)
        self.report(repo, "notes", head="type: note")
        rows = self.score()
        self.assertEqual(set(rows), {"a", "report:o/one/r1"})
        shown = self.run_script("sessions", "show", "report:o/one/r1")
        self.assertIn("The jump test failed. [REDACTED]", shown)
        self.run_script("sessions", "learned", "report:o/one/r1", "--corrections", 0)
        self.score()
        self.assertNotIn("report:", self.run_script("sessions", "next"))
        (self.data / "wiki" / "slow-tests.md").write_text(PAGE)
        self.propose("d1", ["report:o/one/r1"])

    def test_run_report_in_the_current_repository_needs_no_session(self):
        repo = self.repository("one")
        self.report(repo, "r1", head=f"type: run-report\nat: {now()}")
        self.report(repo, "r2", head="type: run-report\nat: yesterday")
        previous = os.getcwd()
        self.addCleanup(os.chdir, previous)
        os.chdir(repo)
        self.assertIn("r2.md: `at` must be a time", self.run_script("sessions", "score", "--no-gh"))
        self.assertIn("report:o/one/r1", self.run_script("sessions", "next", "--repo", "one"))

    def test_projects_file_limits_sessions_and_finds_reports(self):
        games = self.root / "games"
        games.mkdir()
        self.report(self.repository("games/unattended"), "r1")
        self.report(self.repository("work"), "r2")
        self.session("in", user("hello", cwd=str(games / "unattended")))
        self.session("out", user("hello", cwd=str(self.root / "work")))
        self.session("similar", user("hello", cwd=str(self.root / "games-old")))
        self.session("none", user("hello"))
        (self.data / "projects.txt").write_text(f"# games\n{games}\n\n")
        self.assertEqual(set(self.score()), {"in", "report:games/unattended/r1"})
        (self.data / "projects.txt").write_text("games\n")
        self.assertIn("must be an absolute path", self.run_script("sessions", "score", "--no-gh", ok=False))

    def test_a_server_needs_registered_projects_and_a_private_repository(self):
        repo = self.repository("wiki")
        subprocess.run(["git", "-C", repo, "remote", "set-url", "origin", "git@github.com:o/wiki.git"], check=True)
        self.data = repo
        self.assertIn("pushes to a server", self.run_script("wiki", "init", ok=False))
        (repo / "projects.txt").write_text(f"{self.root / 'games'}\n")
        gh = self.root / "bin" / "gh"
        gh.parent.mkdir()
        self.addCleanup(os.environ.__setitem__, "PATH", os.environ["PATH"])
        os.environ["PATH"] = f"{gh.parent}{os.pathsep}{os.environ['PATH']}"
        for private, ok in (("false", False), ("true", True)):
            gh.write_text(f"#!/bin/sh\necho {private}\n")
            gh.chmod(0o755)
            self.run_script("wiki", "init", ok=ok)
        row = {"session_id": "a", "cwd": str(self.root / "work"), "started_at": "2026-01-01T00:00:00Z"}
        (repo / "sessions.jsonl").write_text(json.dumps(row) + "\n")
        self.assertIn("Use a new data directory", self.run_script("wiki", "init", ok=False))

    def test_plugin_scope_needs_a_marketplace_and_repositories(self):
        self.ready()
        self.assertIn("scope must be", self.propose("d1", ["s0"], ok=False, scope="plugin:core", repos=["o/a"]))
        self.assertIn("needs `repos`", self.propose("d2", ["s0"], ok=False, scope="plugin:core@mine"))
        self.propose("d3", ["s0"], scope="plugin:core@mine", repos=["o/a", "o/b"])

    def test_show_hides_secrets(self):
        self.session("a", user("use ghp_" + "a" * 36))
        self.score()
        self.assertIn("[REDACTED]", self.run_script("sessions", "show", "a"))

    def test_index_reports_a_bad_status(self):
        (self.data / "wiki" / "p.md").write_text(PAGE.replace("stable", "active"))
        self.assertIn("status must be", self.run_script("wiki", "index", ok=False))

    def test_init_refuses_a_repository_with_a_server(self):
        repo = self.root / "repo"
        subprocess.run(["git", "init", "-q", repo], check=True)
        subprocess.run(["git", "-C", repo, "remote", "add", "origin", "git@example.com:a/b.git"], check=True)
        self.data = repo / "data"
        self.assertIn("pushes to a server", self.run_script("wiki", "init", ok=False))

    def test_init_refuses_the_claude_directory(self):
        self.data = Path("~/.claude/dream-test").expanduser()
        self.assertIn("protects files", self.run_script("wiki", "init", ok=False))
        self.assertFalse(self.data.exists())

    def test_unwanted_is_never_proposed_again(self):
        self.ready()
        self.propose("d1", ["s0", "s1"])
        self.assertIn("is pending", self.propose("d2", ["s2"], ok=False))
        self.run_script("proposals", "decide", "d1", "reject", "--reason", "unwanted")
        self.assertIn("does not want", self.propose("d3", ["s2", "s3", "s4", "s5"], ok=False, kind="hook"))

    def test_weak_evidence_needs_three_new_sessions(self):
        self.ready()
        self.propose("d1", ["s0", "s1"])
        self.run_script("proposals", "decide", "d1", "reject", "--reason", "weak_evidence")
        self.assertIn("2 of 3", self.propose("d2", ["s0", "s1", "s2", "s3"], ok=False))
        self.propose("d3", ["s0", "s2", "s3", "s4"])

    def test_wrong_form_permits_one_other_form(self):
        self.ready()
        self.propose("d1", ["s0"])
        self.run_script("proposals", "decide", "d1", "reject", "--reason", "wrong_form")
        self.assertIn("same form", self.propose("d2", ["s0"], ok=False))
        self.propose("d3", ["s0"], kind="hook")
        self.run_script("proposals", "decide", "d3", "reject", "--reason", "wrong_form")
        self.assertIn("two forms", self.propose("d4", ["s0"], ok=False, kind="claude-md"))

    def test_organization_needs_repositories_and_takes_a_target(self):
        self.ready()
        self.assertIn("two or more", self.propose("d1", ["s0"], ok=False, scope="organization"))
        self.propose("d2", ["s0"], scope="organization", repos=["o/a", "o/b"])
        self.assertIn("to /chosen", self.run_script("proposals", "decide", "d2", "approve", "--target", "/chosen"))

    def test_approved_pattern_needs_later_evidence(self):
        self.ready()
        self.propose("d1", ["s0"])
        self.run_script("proposals", "decide", "d1", "approve")
        self.assertIn("no later session", self.propose("d2", ["s1"], ok=False))
        self.session("new", user("again", at="2999-01-01T00:00:00Z"))
        self.score()
        self.propose("d3", ["new"])


if __name__ == "__main__":
    unittest.main()
