#!/usr/bin/env -S python3 -B
"""Record proposals and the decisions of the user in proposals.jsonl."""

import argparse
import json
import re
from pathlib import Path

from store import DATA_OPTION, fail, now, open_store, write_jsonl

KINDS = ("skill", "hook", "claude-md")
REASONS = ("unwanted", "weak_evidence", "wrong_form", "no_effect")
NEW_SESSIONS_AFTER_WEAK = 3


def blocked(proposal, history, sessions):
    """Return why a proposal cannot be made now, or None."""
    evidence = set(proposal["evidence"])
    shape = (proposal["kind"], proposal["scope"], proposal["target"])
    past = [p for p in history if set(p["pattern_ids"]) & set(proposal["pattern_ids"])]
    for p in past:
        new = evidence - set(p["evidence"])
        if p["status"] == "pending":
            return f"{p['id']} is pending for the same pattern"
        if p["status"] == "approved":
            if not any(sessions[s]["ended_at"] > p["decided_at"] for s in new):
                return f"{p['id']} is approved, and no later session shows that the pattern continues"
        elif p["reason"] == "unwanted":
            return f"the user does not want this pattern ({p['id']})"
        elif p["reason"] == "weak_evidence" and len(new) < NEW_SESSIONS_AFTER_WEAK:
            return f"{p['id']} had weak evidence: {len(new)} of {NEW_SESSIONS_AFTER_WEAK} new sessions"
        elif p["reason"] == "wrong_form" and shape == (p["kind"], p["scope"], p["target"]):
            return f"{p['id']} was rejected in this same form"
        elif p["reason"] == "no_effect" and not proposal.get("difference"):
            return f"{p['id']} had no effect: set `difference` to say what is materially different"
    if sum(p.get("reason") == "wrong_form" for p in past) > 1:
        return "two forms of this pattern were rejected"
    return None


def cmd_propose(store, args):
    draft = args.draft.expanduser().resolve()
    if draft.parent != store.drafts.resolve():
        fail(f"a draft must be a directory in {store.drafts}")
    proposal = json.loads((draft / "proposal.json").read_text())
    for key in ("title", "kind", "scope", "target", "why", "pattern_ids", "evidence"):
        if not proposal.get(key):
            fail(f"proposal.json: {key} is missing")
    if proposal["kind"] not in KINDS:
        fail(f"kind must be one of {', '.join(KINDS)}")
    if not re.fullmatch(r"general|organization|repo:\S+|plugin:[^\s@]+@[^\s@]+", proposal["scope"]):
        fail("scope must be general, organization, repo:<name> or plugin:<name>@<marketplace>")
    if proposal["scope"] == "organization" and len(proposal.get("repos", [])) < 2:
        fail("an organization proposal needs `repos` with two or more repositories")
    if proposal["scope"].startswith("plugin:") and not proposal.get("repos"):
        fail("a plugin proposal needs `repos` with the repositories of its evidence")
    known = {m.get("x-dream-pattern-id") for _, m in store.pages() if m.get("status") != "deprecated"}
    missing = set(proposal["pattern_ids"]) - known
    if missing:
        fail(f"no current wiki page for pattern {', '.join(sorted(missing))}")
    sessions = store.sessions()
    unknown = set(proposal["evidence"]) - set(sessions)
    if unknown:
        fail(f"unknown evidence session {', '.join(sorted(unknown))}")
    if not any(p.is_file() and p.name != "proposal.json" for p in draft.rglob("*")):
        fail("the draft has no content file")
    history = store.proposals()
    if any(p["id"] == draft.name for p in history):
        fail(f"{draft.name} was used before: choose a new draft name")
    reason = blocked(proposal, history, sessions)
    if reason:
        fail(f"blocked: {reason}")
    row = {"id": draft.name, **proposal, "status": "pending", "reason": None, "note": None}
    write_jsonl(store.proposals_path, [*history, {**row, "proposed_at": now(), "decided_at": None}])
    print(f"pending: {draft.name}")


def cmd_list(store, args):
    for p in store.proposals():
        if args.status and p["status"] != args.status:
            continue
        print(
            f"{p['id']} [{p['status']}{': ' + p['reason'] if p['reason'] else ''}] {p['kind']} {p['scope']}"
            f" patterns={','.join(p['pattern_ids'])} evidence={len(p['evidence'])}\n"
            f"  {p['title']}\n  target: {p['target']}\n  draft: {store.drafts / p['id']}"
            + (f"\n  repositories: {', '.join(p['repos'])}" if p.get("repos") else "")
            + (f"\n  note: {p['note']}" if p["note"] else "")
        )


def cmd_decide(store, args):
    if args.decision == "reject" and not args.reason:
        fail(f"a rejection needs --reason: {', '.join(REASONS)}")
    rows = store.proposals()
    row = next((p for p in rows if p["id"] == args.id), None) or fail(f"unknown proposal {args.id}")
    if row["status"] != "pending":
        fail(f"{args.id} is already {row['status']}")
    row.update(
        status="approved" if args.decision == "approve" else "rejected",
        reason=args.reason if args.decision == "reject" else None,
        note=args.note,
        target=args.target or row["target"],
        decided_at=now(),
    )
    write_jsonl(store.proposals_path, rows)
    print(f"{row['status']}: {args.id}")
    if row["status"] == "approved":
        print(f"apply {store.drafts / args.id} to {row['target']}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    p = sub.add_parser("propose", parents=[DATA_OPTION], help="record a draft as a pending proposal")
    p.add_argument("draft", type=Path)
    p.set_defaults(run=cmd_propose)
    p = sub.add_parser("list", parents=[DATA_OPTION], help="list proposals and decisions")
    p.add_argument("--status", choices=("pending", "approved", "rejected"))
    p.set_defaults(run=cmd_list)
    p = sub.add_parser("decide", parents=[DATA_OPTION], help="record the decision of the user")
    p.add_argument("id")
    p.add_argument("decision", choices=("approve", "reject"))
    p.add_argument("--reason", choices=REASONS)
    p.add_argument("--note")
    p.add_argument("--target", help="location that the user selected")
    p.set_defaults(run=cmd_decide)
    args = parser.parse_args()
    args.run(open_store(args), args)


if __name__ == "__main__":
    main()
