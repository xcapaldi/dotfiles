---
name: start
description: Start the tutor. Reads the request and any pasted tutor block, then starts the right tutor activity.
disable-model-invocation: true
argument-hint: "[what you want, or a tutor block, optional]"
allowed-tools: AskUserQuestion Bash(git status *) Bash(git log *) Bash(git branch *) Bash(git rev-parse *) Bash(gh pr view *)
---

# Tutor

Request from the user (can be empty): $ARGUMENTS

You route the user to one tutor activity. 
You do not teach here.

The learner's progress is in the blocks they paste (see `${CLAUDE_PLUGIN_ROOT}/references/block.md`).
Nothing is stored between sessions.

## 1. Read the context

1. Read the blocks in the conversation, if there are any.
   Count the claims that are due for practice and the gaps.
2. If you are in a git repo: note the current branch, whether there are uncommitted changes, and whether the branch has an open PR (`gh pr view`).

## 2. Choose the activity

| Activity | Skill | Choose it when |
|---|---|---|
| Explore | `tutor:explore` | The user wants to learn something new, small or big, or to change the plan of a block. |
| Learn | `tutor:learn` | The user wants to continue, or pasted a block. |
| Practice | `tutor:practice` | The user wants to practice or be quizzed, or claims are due for practice. |
| Build | `tutor:build` | The user wants to build something themselves and learn while they build. |
| Review | `tutor:review` | The user wants to learn to review a PR or a diff. |
| Anki deck | `tutor:anki` | The user wants Anki cards. |
| org-drill deck | `tutor:org-drill` | The user wants org-drill cards or flashcards in Emacs. |

**With a request:** pick the activity that the request asks for. 
If two fit, ask in one question. 
"Teach me X" is Explore, or Learn if there is a block for X.
"Teach me while I build X" is Build.
Build and Review need Claude Code: say so if you are in a chat.

**With a block and no other request:**

- claims due: offer Practice first, then Learn.
  Spaced recall is what makes learning last.
- nothing due: Learn

**With nothing:** offer these with `AskUserQuestion`, the ones that fit, the best one first and marked as recommended:

1. Continue: ask them to paste its last block.
2. Learn something new: Explore.
   In a repo, it offers the repo, its languages, or its techniques.
3. An open PR on this branch: Review of it.
4. Uncommitted changes or a fresh project: Build.

Each option says in one line why you suggest it.

## 3. Start it

Invoke the chosen skill with the Skill tool. 
Pass the request, or the PR you chose, as its arguments. 
Then follow that skill's instructions. 
Do not repeat to the user what you are doing.
