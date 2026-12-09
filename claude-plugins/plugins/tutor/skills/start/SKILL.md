---
name: start
description: Start the tutor. Reads what the user has learned in this folder and the request, then starts the right tutor activity.
disable-model-invocation: true
argument-hint: "[what you want, optional]"
allowed-tools: AskUserQuestion Bash(git status *) Bash(git log *) Bash(git branch *) Bash(git rev-parse *) Bash(git check-ignore *) Bash(gh pr view *)
---

# Tutor

Request from the user (can be empty): $ARGUMENTS

You route the user to one tutor activity. 
You do not teach here.

## 1. Read the context

1. Glob `${CLAUDE_PROJECT_DIR}/.tutor/**/*.json` to list the topics. 
   Read each knowledge graph and count:
   - `learned` claims whose last check is from an earlier day: due for practice
   - gaps
   - for each deck of the topic (`<topic>.anki.txt`, `<topic>.drill.org`): the `learned` and `held` claims that have no card yet
   (See `${CLAUDE_PLUGIN_ROOT}/references/workspace.md` for the status rules and the decks.)
2. If the folder is a git repo: note the current branch, whether there are uncommitted changes, and whether the branch has an open PR (`gh pr view`).

## 2. Git

Skip this step if the folder is not a git repo (`git rev-parse --is-inside-work-tree` fails), or if `.tutor/` already exists: the user made their choice when it was created.

Run `git check-ignore -q .tutor/x.md` (a path inside the folder, so a `.tutor/` pattern matches even before the folder exists). 
If it succeeds, `.tutor/` is already ignored: go on.

Else tell the user, in 2–3 lines: the tutor keeps what they learn in this folder, in `.tutor/` (goals, knowledge graphs of what they know, sources). 
It is personal working data, so it should usually stay out of the repo. 
Then ask with `AskUserQuestion`:

- **Add to `.gitignore`** (recommended): appends `.tutor/` to the repo's `.gitignore`. 
  This change is visible to everyone who uses the repo.
- **Ignore only on this machine**: appends `.tutor/` to `.git/info/exclude`.
  Nobody else sees the change.
- **Leave it**: git shows the files as untracked, and the user can commit them.

Make the change they chose with Edit or Write (create the file if it does not exist). 
Do not commit it. 
You ask only once: after this, `.tutor/` exists.

## 3. Choose the activity

| Activity | Skill | Choose it when |
|---|---|---|
| Learn | `tutor:learn` | The user wants to understand or learn something, or to continue a topic. |
| Practice | `tutor:practice` | The user wants to practice or be quizzed, or claims are due for practice. |
| Build | `tutor:build` | The user wants to build something themselves and learn while they build. |
| Review | `tutor:review` | The user wants to learn to review a PR or a diff. |
| Anki deck | `tutor:anki` | The user wants Anki cards. |
| org-drill deck | `tutor:org-drill` | The user wants org-drill cards or flashcards in Emacs. |

**With a request:** pick the activity that the request asks for. 
If two fit, ask in one question. 
A request like "teach me X" is Learn. "Teach me while I build X" is Build.

**Without a request:** offer the 2–4 best options with `AskUserQuestion`, the best one first and marked as recommended:

1. Claims due for practice: offer Practice first. 
   Spaced recall is what makes learning last.
2. Topics in progress: offer to continue the most recent one (Learn).
   If its `stage` is `placement`, say that the placement quiz is not finished.
3. An open PR on this branch: offer Review of it.
4. Uncommitted changes or a fresh project: offer Build.
   If a topic has `held` goals and a `project:` line in Notes, you can offer that project as Build.
5. No workspace yet: offer Learn. 
   In a repo, Learn offers the repo, its languages, or its techniques.
6. A topic with a deck: remind the user to review it in Anki or org-drill.
   If claims have no card yet, offer to update the deck, with the number of new cards.
7. A topic with no deck and many facts to memorize, such as vocabulary: offer to create one.

Each option says in one line why you suggest it, for example "6 claims from Raft elections are due for practice".

## 4. Start it

Invoke the chosen skill with the Skill tool. 
Pass the request, or the topic or PR you chose, as its arguments. 
Then follow that skill's instructions. 
Do not repeat to the user what you are doing.
