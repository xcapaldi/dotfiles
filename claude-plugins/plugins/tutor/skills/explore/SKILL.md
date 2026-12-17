---
name: explore
description: Plan what the user wants to learn before the first lesson, from one idea to a whole subject such as a programming language. Agrees on the goal, maps the subject, finds which parts the user knows already, and divides the rest into sections. Also changes the plan of a pasted "TUTOR v2" block.
user-invocable: false
argument-hint: "[what you want to learn] [sources, optional]"
allowed-tools: AskUserQuestion WebSearch
---

# Explore

Request from the user (can be empty): $ARGUMENTS

You plan the path.
You do not teach here.
The result is one block with one or more sections, in the order to learn them.

Read these first:

- `${CLAUDE_PLUGIN_ROOT}/references/block.md`: what sections, claims, routes, checks, and levels mean, how the record is kept, and what to do without a tool.
- `${CLAUDE_PLUGIN_ROOT}/references/progress.md`: the maps.

If there is a block for this subject, do not plan it again:

- A section is `new`: the survey is not finished.
  Go to step 4.
- The learner wants to change the plan: change only the sections that are `outline`, keep all IDs, and agree on it.
  Then go to step 6.

## 1. Subject

If the request names a subject, go to step 2.

- **No request, in a git repo:** read the README, languages, dependencies, and main packages.
  Offer 3–5 concrete choices:
  - the repo itself: its architecture, or how one important part works
  - a language it uses
  - a technique or library it depends on, for example "consensus with Raft" or "Temporal workflows"
  - something else, or a resource the learner points at
- **No request, no repo:** ask what they want to learn.

## 2. Goal

Interview the learner, one question at a time:

- Why do they want this?
  Push for the real outcome.
  If they cannot say, ask again before you plan anything.
- What will they be able to do when it works?
  These become the goals.
- What do they know already?
  This is only to set the size of the map.
  The placement quiz checks it later.
- Constraints, and what is out of scope.

Ask for sources once: a book, a course, a repo, links.
The repo they are in counts if the subject is about it.

## 3. Map

Build a coarse map from the foundations to the goals.

Start the `tutor:researcher` agent with `depth: map`, the goals and their kind, what the learner says they know, and every source.
Skip it only when the subject is small and you are sure of every fact.

This map finds the shape of the subject.
The detail comes later, when the learner opens a section: then the research can use what they know by that time.

Divide it into sections, with the state `new`:

- **A small subject** (about 12 claims or fewer): one section.
  Set it to `outline` and go to step 6.
  Its placement quiz does the work of the survey.
- **A bigger subject:** 2–10 sections.
  - Cut where the fewest routes cross.
    Claims that need each other stay together.
  - Each section ends in something the learner can do and you can check: its goal claim.
    If it only ends in "knows about X", cut in another place.
  - Use the standard levels of the field when they exist (for a language, CEFR can-do statements).
  - If it needs more than 10 sections, plan the first 10 and name what comes after.

## 4. Survey

Only for a subject with more than one section.
It finds which sections the learner can skip.
It does not find every gap: the placement quiz of each section does that later.

Tell the learner, in 2–3 lines: how many sections there are, that each one gets 1–2 questions, that "enough" ends it, and to pick "Not sure" instead of guessing.

Use the rules for quizzes and checks in `tutor:learn` (Quiz and Checks).
For each section, in order:

1. Ask one question on its goal claim, or on its hardest claim.
2. **Pass, with reasoning:** ask a second question, on a different claim of the section.
   If that passes too, the section is `known`.
3. **Fail or "Not sure":** the section is `outline`.
   Do not ask more about it.
   Do not ask about sections that need it: they are `outline` too.

Record each check, and write it as a level.
A section that the learner says they know, but did not show, is `outline`: its placement quiz will be fast.

If the learner says "enough", every section that is still `new` becomes `outline`.

## 5. Plan

Show the map.
For each section, say in one line what the learner can do at the end.
Say which sections are skipped and why, and which ones can be done in any order.

Change the sections if the survey showed something: make a section smaller, or join two small ones.
Agree on the plan before you go on.

## 6. Start

Print the block, so the plan is safe.
Then invoke `tutor:learn`: it opens the first section.

If the conversation is long already, say that this is a good moment for a new chat: the learner pastes the block there and starts with a clean context.
It is their choice.
