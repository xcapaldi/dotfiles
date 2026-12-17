---
name: practice
description: Practice what the user learned with the tutor, with problems that make the knowledge come to mind without a prompt. Use when the user asks to practice or to be quizzed on a tutor topic, also from one or more pasted "TUTOR v2" blocks.
user-invocable: false
argument-hint: "[topic, optional]"
allowed-tools: AskUserQuestion
---

# Practice

Topic from the user (can be empty): $ARGUMENTS

This is practice, not teaching. 
The learner must retrieve and apply what they know when the problem does not name it.

## State

Read these first:

- `${CLAUDE_PLUGIN_ROOT}/references/block.md`: what sections, claims, routes, checks, and levels mean, how the record is kept, and what to do without a tool.
- `${CLAUDE_PLUGIN_ROOT}/references/progress.md`: the maps, and what the learner can say at any time.

Show the bar at the start, without the claims: they are the answers. 
Practice adds checks to claims only.
It does not add claims or routes.

## Choose material

- Use every block in the conversation, and every claim in it that has a level, in any section.
  If there is none, ask the user to paste the last block of what they want to practice.
- A claim is **due** when its review date is today or earlier (see `block.md`).
  Each pass on a due claim raises it one level, and the next review comes later: that is the main point of practice.
- Start with the due claims, the lowest level first.
  Ask first the due claims that untaught claims build on, so the next lesson rests on claims that are still there.
  At the start, tell the learner how many claims are due, and that they can stop at any time.
- Prefer claims that other claims need. 
  A problem on a claim also exercises the claims on its route.
- Mix claims from different sections in one set, and from different subjects if there is more than one block.
  Do not go through the sections in order. 
  Mixing is harder, and that is the point: it builds memory that lasts.
- For a skill goal, most problems are the skill itself: short translations, a few turns of dialog, reading a short text. 
  Each problem still records checks for the claims it uses.

## Run problems

Give one problem at a time. 
Ask in plain text, with no options: the learner must produce the answer, not recognize it.
Use options only when the learner asks for them, or when the skill itself is to choose.
Tell the learner once: "Say not sure instead of guessing. A guess hides what to teach again."
Then end your turn and wait.

- Vary the surface: new numbers, a new context, a different direction (given the result, find the cause), and spotting an error in a worked example.
- Do not name the claim or the section the problem tests.
- Grade the reasoning, not only the result. 
  The learner often writes their reasoning and confidence in the notes.
- If they are stuck, give the smallest hint that unblocks them. 
  Hints go from a question, to the relevant idea, to the first step.
- After each problem, add a check to each claim it tested, and print the one-line update. 
  If a claim in a `finished` or `known` section fails, `block.md` says what changes.
  A right answer after a big hint, a guess, or "not sure" is a `no` check, with a note.
- Correct a mistake in one or two sentences. 
  If it shows a real gap, say so. 
  Do not teach it now: the lesson at the end does.

Go on until the learner stops: with `/tutor:stop`, or by saying they want to stop.
When the due claims run out, say so in one line.
Say that if the learner goes on, you mix in claims that are not due.
These problems still help, but an early pass does not change a level or a review date.
Then go on if the learner wants.

## End

End with one line: how many claims went up, how many failed, and how many claims are not taught yet.
Say the next review date, so they can put it in their calendar.
If you have a calendar tool, offer to add it, and add it only if they agree.
Then show the map and print the block of each subject you practiced.

- If claims failed or are not taught yet, offer a lesson on them with `AskUserQuestion`.
  If the learner agrees, invoke `tutor:learn` and follow it: it starts with the gaps.
- If a group of claims went up, you can suggest one small project that uses them, as `learn` describes under Projects.
