---
name: dream
description: "Learn from past Claude Code sessions: update the wiki of recurring patterns, draft skills, hooks and CLAUDE.md rules, and review them with the user. Use when the user asks to run dream, to learn from past sessions, or to review dream proposals."
argument-hint: "[repository]"
allowed-tools:
  - Bash("${CLAUDE_PLUGIN_ROOT}/scripts/proposals.py" list *)
  - Bash("${CLAUDE_PLUGIN_ROOT}/scripts/proposals.py" decide *)
---

# Dream

Type each command exactly, with the quotes, because the permission matches the text.

If `$ARGUMENTS` is not empty, it names one repository. Give it as the argument of both skills in steps 1 and 2. Sessions of other repositories then stay in the queue.

`projects.txt` in the data directory lists the folders that dream can read, one on each line. If the file does not exist, dream reads all projects. Only the user changes this file.

If the data directory is in a repository with a remote, run `git pull --ff-only` in it before step 1. After the review, commit all changes in it and push them. If a command fails, tell the user and do not force it.

## Steps

1. Run the `dream:wiki-maintainer` skill. Each run reads one batch of sessions in a new context and saves its progress. Run it again until no session waits. Do not ask the user between runs. Give one line of progress after each run.
   Stop early only if two runs in sequence do not decrease the number of waiting prompts, or if a usage limit stops you. A later run continues from the same point.
2. Run the `dream:proposer` skill, with no argument other than the repository. Run it also if no session was waiting, because an earlier run can have stopped before this step. If step 1 stopped early, tell the user and continue with the pages that exist.
3. Run `"${CLAUDE_PLUGIN_ROOT}/scripts/proposals.py" list --status pending --data "${user_config.data_dir}"`. The list includes proposals from earlier runs.
4. Review the pending proposals with the user. See [Review](#review).

Do not read transcripts or wiki pages in this session. The two skills do that in their own context.

## Review

Show each proposal: the change, the evidence, and where it goes. For an earlier proposal, read its draft directory first.
Then ask the user to approve or reject each one. Do not decide for the user.

If the scope is `organization`, say that the change affects more than one repository and name them. Ask where it must go.
If the scope is `plugin:<name>@<marketplace>`, name the repositories that gave the evidence. Say that the change affects each repository that uses the plugin.

- **Approve:** run `"${CLAUDE_PLUGIN_ROOT}/scripts/proposals.py" decide <id> approve --data "${user_config.data_dir}"`. Add `--target <path>` if the user gave a location or changed it. Then apply the draft to the target. If the target is a chezmoi source file, tell the user to run `chezmoi apply`. If the target is in a plugin, change its source repository, not the copy in `~/.claude/plugins/`. If there is no local clone, ask the user where to make one. If `plugin.json` has a `version`, increase it, because installed copies do not update without that.
- **Reject:** ask why, then run `"${CLAUDE_PLUGIN_ROOT}/scripts/proposals.py" decide <id> reject --reason <reason> --note "<words of the user>" --data "${user_config.data_dir}"`.
- **No answer, or nobody is there to answer:** leave it pending. The next run shows it again.

| Reason | Effect |
|---|---|
| `unwanted` | Never proposed again |
| `weak_evidence` | Proposed again after 3 new sessions |
| `wrong_form` | Proposed one more time, as a different kind or in a different location |
| `no_effect` | Proposed again only with a materially different change |

At the end, report what was applied and where, what was rejected, and what is still pending.
