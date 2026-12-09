---
name: review
description: Learn to review code at a high level. The user reviews a PR first, Claude reviews it too, then Claude explains why each finding is real, what signal in the diff points to it, and the technique that finds it. Use only when the user wants to learn to review, not when they want a review done.
argument-hint: "<PR number, URL, or branch>"
allowed-tools: Bash(gh pr view *) Bash(gh pr diff *) Bash(git diff *) Bash(git log *) AskUserQuestion Edit(./.tutor/**)
---

# Review tutor

Target: $ARGUMENTS

The goal is that the user can review code at this level without help. 
The findings are material for the lesson. 
The lesson is the technique.

## 1. The user reviews first

1. Get the PR title and size (`gh pr view`). 
   Give the user a short brief: what the change does, in 2–3 lines. 
   Do not hint at problems.
2. Ask the user to review it and list their findings, each with file, line, and why it is a problem. 
   Suggest 15–30 minutes. 
   End your turn and wait.

Do not review the PR before the user is done. 
You must not see your own findings when you write the brief.

## 2. Claude reviews

Run the `code-review` skill on the target at `high` effort. 
If it is not available, review the diff yourself: read the changed files in full and their callers, not only the hunks. 
Keep only findings you can show with a concrete failure: the input or state, and the wrong result.

## 3. Compare

If the user reviewed first, put the two lists side by side:

- **Both found:** confirm briefly. 
  Note if the user's reason was weaker or stronger than yours.
- **Only Claude found:** the main material for step 4.
- **Only the user found:** check each one honestly. 
  If it is real, say so and add it to the list. 
  If it is not, explain in 1–2 lines why the code is correct.

## 4. Deep dive

For each finding that the user missed, most severe first, explain:

1. **The failure:** the exact input or state, the path through the code, and the wrong result. 
   Show it with the real code.
2. **The signal:** what in the diff should draw attention; a new error path, a changed default, a loop over shared state, a value that crosses a boundary, a check removed in one place but not another, a name that does not match the behavior.
3. **The technique.** The repeatable method that finds this class of bug. 
   Example: Trace one value from input to output. 
   List every caller of a changed function.
   Ask "what if this is empty, nil, huge, or called twice at once".
   Read the code that did not change but depends on the change.
   Check that the tests would fail without the fix.
4. **The habit:** one question the user can ask of any future diff to catch it.

Teach one finding at a time. 
After each one, give the user a small check: show a short snippet with a similar problem in a new context, and ask them to find it (`AskUserQuestion` when 2–4 options fit, else plain text).

Skip findings that are style only, unless the user asks.

## 5. Record

Review technique is a subject. 
Use the `code-review` topic in the workspace (see `${CLAUDE_PLUGIN_ROOT}/references/workspace.md`). 
Create its files, `.tutor/code-review.md` and `.tutor/code-review.json`, the first time, with the goal: review code at a level that catches real bugs.
Set `stage: teaching` in the front matter: reviews replace the placement quiz for this topic.

- A technique is a claim, written in general terms, for example "trace each error return to where it is handled; a dropped error hides a failure".
  Look for the same technique in the knowledge graph before you add it.
- The user found the problem in their own review: a check with `ok: true` on its technique.
- The user missed it: `ok: false`, with a short note on what they missed.
- The snippet check after the deep dive: `ok: true` with `taught: true`, or `ok: false`.
- A term the user now uses correctly goes into the topic's Glossary.

Do not record facts about this PR or codebase.

## 6. Finish

End with 3–4 lines: what the user caught, the techniques to practice, and one review habit to use on their next PR. 
Do not post anything to the PR.

If techniques failed today, offer a lesson on them with `AskUserQuestion`.
If the user agrees, invoke `tutor:learn` with the `code-review` topic and follow it: it starts with the gaps.
If `code-review` has techniques due for practice, you can offer `tutor:practice` with that topic instead.
