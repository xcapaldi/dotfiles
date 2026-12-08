---
name: practice
description: Practice what the user learned with the tutor, with problems that make the knowledge come to mind without a prompt.
user-invocable: false
argument-hint: "[topic, optional]"
allowed-tools: AskUserQuestion Edit(./.tutor/**)
---

# Practice

Topic from the user (can be empty): $ARGUMENTS

This is practice, not teaching. 
The learner must retrieve and apply what they hold when the problem does not name it.

## Workspace

Read `${CLAUDE_PLUGIN_ROOT}/references/workspace.md` for the location and the formats. 
Practice adds checks to the claims of a topic's knowledge graph only.
It does not add claims or routes.

## Choose material

- With a topic: use that topic's file.
  Ask if missing a topic.
  If the user wants an area, practice all topics that have been "learned" at least once.
- Order: `learned` claims first, then gaps, then `held` claims checked longest ago.
  A `learned` claim that passes on a later day becomes `held`: that is the main point of practice.
- Prefer claims that other claims need. 
  A problem on a claim also exercises the claims on its route.
- Mix claims from different topics in one set when they connect. 
  Mixing is harder, and that is the point: it builds memory that lasts.
- For a skill goal, most problems are the skill itself: short translations, a few turns of dialog, reading a short text. 
  Each problem still records checks for the claims it uses.

## Run problems

Give one problem at a time. 
Use `AskUserQuestion` when the answer fits 2–4 options. 
Ask as plain text when the learner must work something out. 
Then end your turn and wait.

- Vary the surface: new numbers, a new context, a different direction (given the result, find the cause), and spotting an error in a worked example.
- Do not name the claim the problem tests.
- Grade the reasoning, not only the result. 
  The learner often writes their reasoning and confidence in the notes.
- If they are stuck, give the smallest hint that unblocks them. 
  Hints go from a question, to the relevant idea, to the first step.
- After each problem, add a check to each claim it tested. 
  A right answer after a big hint is `ok: false`, with a note.
- Correct a mistake in one or two sentences. 
  If it shows a real gap, say so and offer to learn it later (`/tutor:start`). Do not teach it now.

Stop after about 5–8 problems, or when the learner asks. 
End with one line on what held and what did not.
