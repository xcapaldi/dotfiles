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
- A claim is **due** when it is `learned` and its last check is from an earlier day.
  A due claim that passes becomes `held`: that is the main point of practice.
- Start with the due claims.
  Ask first the due claims that untaught claims build on, so the next lesson rests on claims that are still there.
  At the start, tell the learner how many claims are due, and that they can stop at any time.
- Prefer claims that other claims need. 
  A problem on a claim also exercises the claims on its route.
- Mix claims from different topics in one set when they connect. 
  Mixing is harder, and that is the point: it builds memory that lasts.
- For a skill goal, most problems are the skill itself: short translations, a few turns of dialog, reading a short text. 
  Each problem still records checks for the claims it uses.

## Run problems

Give one problem at a time. 
Use `AskUserQuestion` when the answer fits 2–4 options, plus a "Not sure" option. 
Tell the learner once: "Pick Not sure instead of guessing. A guess hides what to teach again."
Ask as plain text when the learner must work something out. 
Then end your turn and wait.

- Vary the surface: new numbers, a new context, a different direction (given the result, find the cause), and spotting an error in a worked example.
- Do not name the claim the problem tests.
- Grade the reasoning, not only the result. 
  The learner often writes their reasoning and confidence in the notes.
- If they are stuck, give the smallest hint that unblocks them. 
  Hints go from a question, to the relevant idea, to the first step.
- After each problem, add a check to each claim it tested. 
  A right answer after a big hint, a guess, or "Not sure" is `ok: false`, with a note.
- Correct a mistake in one or two sentences. 
  If it shows a real gap, say so. 
  Do not teach it now: the lesson at the end does.

Go on until the learner stops: with `/tutor:stop`, or by saying they want to stop.
A claim is due when it is `learned` and its last check is from an earlier day.
When the due claims run out, say so in one line.
Say that if the learner goes on, you mix in claims that are not due: `learned` claims from today and `held` claims.
These problems still help, but a check on the same day cannot make a claim `held`.
Then go on if the learner wants.
## End

End with one line: how many held, how many failed, and how many claims of the topic are not taught yet.

- If claims failed or are not taught yet, offer a lesson on them with `AskUserQuestion`.
  If the learner agrees, invoke `tutor:learn` with the topic and follow it: it starts with the gaps.
- If a group of claims held well, you can suggest one small project that uses them, as `learn` describes under Projects.
