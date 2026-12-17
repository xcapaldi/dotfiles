# Progress at a glance

Draw these maps in a code block.
They come from the claims and checks each time.
They are never the record.

Each claim has a level from 0 to 5 (see `block.md`).
Its bar has 5 cells: one `█` for each level, and `░` for the rest.

The bar of a section has one cell for each claim, highest level first:

| Cell | Level |
|---|---|
| `█` | 4 or 5: at the target |
| `▓` | 2 or 3 |
| `▒` | 1 |
| `░` | 0, or not checked |
| `·` | not checked, in a section that is `known` |

Count cells.
Do not calculate a percentage.

## The map

Show it at the start of a lesson, after a survey or a placement quiz, when a section is finished, at the close, and when the learner says "show progress".

**The claims are the answers.**
Before and during a survey, a placement quiz, or practice, show only the lines with bars.
Show the claims when it ends.

```text
Rust                                       0 of 15 claims at level 4
────────────────────────────────────────────────────────────────
 1 Ownership         ▓▓▓▓    finished
 2 Borrowing         ▒▒░░    ← open
 3 Traits            ░░░     after 2
 4 Error handling    ▓·      known
 5 Concurrency       ░░      after 2, 3
────────────────────────────────────────────────────────────────
 2 Borrowing: fix a borrow error in a short function

 █░░░░ 1  C5  A reference borrows                review 12-21
 █░░░░ 1  C6  Many shared or one mutable         review 12-21
 ░░░░░ 0  C7  No reference outlives its value    ← now
 ░░░░░ -  C8  Fix a borrow error                 needs C7
────────────────────────────────────────────────────────────────
 Next review: 12-21 (C3, C4, C5, C6)
```

- The top part has one line for each section.
  `after 2` names the sections whose claims its claims need and that are not `finished` or `known` yet.
  With none, it says `ready`.
- The middle part is the open section only.
  If the learner asks about another section, show that one.
- A subject with one section has no top part, except its bar.
- Shorten each claim to a few words.
- Sort claims by level, highest first, then in the order to learn them.
- The last column: the review date, or `due`, or `ready` for a claim that is ready to teach, or `needs` and the claims that are missing.
- Mark the claim you teach now with `← now`.
- The last line gives the next review date and its claims, from every section.
  If some are due now, it says `Due now:` and their number first.

## One-line update

After each check in a lesson, and after each claim in practice:

```text
█░░░░ 1  C7   Borrowing ▒▒▒░   next: C8 Fix a borrow error
```

In the survey, in the placement quiz, and in practice, do not show `next`: it would tell the learner what the next question tests.

## What the learner can say

Tell them once, at the start of the first session, in one line.

| They say | You do |
|---|---|
| "show progress" | Show the map. |
| "save state" | Print the block. |
| "just tell me" | Give the answer for this question. Record a `no` check with the note "asked for the answer", and go on. |
| "harder", "easier" | Change the size of the steps and the difficulty of the questions. Add it to Notes as a preference. |
| "enough" | End the survey or the placement quiz, and go on to the next step. |
| "skip this section", "do 5 first" | Change the plan. Say what the section needs that is missing. |
| "stop" | Close the session. |
