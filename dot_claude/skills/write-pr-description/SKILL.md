---
name: write-pr-description
description: "Write PR descriptions that give the reviewer a clear picture of the goal and the change before they read the code, and serve as a durable record for future readers. Use this skill whenever opening or editing a pull request description."
user-invocable: false
---

# Pull Requests

A pull request is a piece of UX.
The user is the reviewer: a human or an AI, with limited attention, who must decide if the change is correct.
A second user comes later: an engineer who runs `git blame` on a line and asks *why*.
Design every PR so that both users get a clear picture fast, and feel confident when they open the Files tab.

## Before you write

Collect the facts first. 
Do not write from memory of the session.

- The full diff against the base: `gh pr diff <n>` or `git diff <base>...HEAD`.
- The commits and their messages.
- The linked issue or ticket, and the larger project or epic, if there is one.
- Earlier PRs in the same series (`gh pr list --author @me --state all --search "<topic>"`).
- The title style of the repo: `gh pr list --state merged --limit 20 --json title`. Follow it.

Then answer these questions in one sentence each. 
If you cannot, the PR is not ready, or it is too big.

1. What problem does this solve, and for whom?
2. What does the PR change to solve it?
3. Where is the risk? What could break?
4. What do I want from the reviewer?

## Anatomy of a description

Use this order. 
Every part except the lead is optional. 
Add a part only when it earns its place.

| Part | Purpose | Form |
|---|---|---|
| **Context banner** | Place the PR in a stack, series or project | One `[!NOTE]` alert. Only for multi-PR work |
| **Lead** | Why + what | One short paragraph. No heading above it |
| **Picture** | Show the shape of the change | A diagram, table or before/after |
| **Reviewer guide** | Where to look, and what feedback you want | 2–4 bullets |
| **Alert** | The one thing a reviewer must not miss | One `[!WARNING]` or `[!CAUTION]` |
| **Folds** | Detail on demand | `<details>` blocks |
| **Footer** | Close issues, link tickets | `Closes #123` |

The visible part (everything outside folds) must fit on one screen.
For most PRs that is 50–150 words plus one picture.
A one-line fix needs one sentence.

### Lead

Open with the purpose, as a plain paragraph. 
The title is already the heading.

- Start with what the PR does: "Fixes …", "Adds …", "Removes …".
- Give the reason in the same paragraph. 
  Link the issue, incident or user report.
- Give enough context that a reader who does not know the project history understands the problem. 
  Do not make them open the ticket to learn *why*.

### Picture

One good picture replaces a paragraph. 
Choose by the shape of the change:

| The change… | Use |
|---|---|
| alters control flow or a call sequence | Mermaid `sequenceDiagram` or `flowchart TD` |
| adds or changes states or a lifecycle | Mermaid `stateDiagram-v2` |
| changes a schema or data model | Mermaid `erDiagram`, or a table of columns |
| changes config, flags, limits or behaviour per case | A before/after table |
| moves data between systems | Mermaid `flowchart` with the systems as nodes |
| is a small layout or tree that Mermaid draws badly | An ASCII diagram in a `text` block |
| changes UI or any visible output | Screenshots, before/after side by side |
| changes performance | A table of numbers, with units and the method in a fold |

Rules for pictures:

- **Tall, not wide.** 
  The PR column is narrow. 
  Use `flowchart TD`, not `LR`, for more than 4 nodes.
- **Small.** 3–8 nodes. 
  Show only the part that changes. 
  Put a large diagram in a fold.
- **Mark the change.** 
  Label new or changed nodes, for example `New["✨ Cache"]` (Mermaid does not render `:shortcodes:`), or use a `classDef` with a single highlight style.
- **No diff in prose.** 
  Do not paste code that is in the diff. 
  Show code only when it is not in the diff: a command, a config sample, an output.

### Reviewer guide

Tell the reviewer how to spend their attention. 
Use bullets, and reference code by path in backticks.

- Where to start reading, when it is not obvious.
- The risky part, and why it is risky.
- What is mechanical and can be skimmed (renames, generated code, moved files).
- The kind of feedback you want: a check of the approach, a close read of one function, a naming review.

To show a specific line, paste a permalink (`https://github.com/<o>/<r>/blob/<sha>/<path>#L10-L20`) on its own line. 
GitHub renders it as a code snippet.

Skip the guide when the diff is small and obvious.

### Alerts

Use at most one alert in the visible part, plus the context banner.
Choose by consequence:

- `[!NOTE]`: the context banner. Background the reader needs.
- `[!IMPORTANT]`: a decision the reviewer must make, or a required order of deploy.
- `[!WARNING]`: a breaking change, a migration, or a manual step.
- `[!CAUTION]`: a risk of data loss, a security effect, or an action that cannot be undone.

Never nest alerts. Never put an alert inside a fold.

### Folds

Put on-demand detail in `<details>` blocks. Give each `<summary>` a specific name, so the reader knows what they get before they open it.

- Good: `<summary>Why not a fixed window</summary>`, `<summary>Latency before and after</summary>`
- Bad: `<summary>Details</summary>`, `<summary>More info</summary>`

Typical folds: rejected alternatives, design rationale, large diagrams, screenshots, logs, benchmarks, rollout steps.
Leave one blank line after `</summary>` and before `</details>`, or the markdown inside does not render.
Use `<details open>` only for content most reviewers need but that is long.

### Testing

Do not add a test section by default. 
Test results go in a PR comment.
Add a `Testing` fold only when the reviewer must do something special to test: a setup, a feature flag, a data fixture, a manual step.
Then write it as numbered steps, one action per step.

### Footer

- `Closes #123` or `Fixes #123` for issues this PR closes. One per line.
- Links to tickets, design docs and related PRs that do not fit in the lead.
- Ticket IDs go here or in the lead. Never in the code.

## Style

- Write in Simplified Technical English. 
  See the `simplified-technical-english` skill.
- **Do not hard-wrap.** 
  GitHub renders a single newline in a PR body as a line break. 
  Write each paragraph and each bullet on one line.
- **No generic headings.** 
  Never `Summary`, `Overview`, `Changes`, `What`, `Why`, `How`. 
  Most PRs need no headings. 
  If a part earns a heading, name it for its content: `Rollout order`, `Schema change`.
- **Bold** a key term once, where it is defined. 
  Do not bold whole sentences.
- Use `code` for paths, identifiers, flags, commands and values.
- Use tables for anything with two or more dimensions. 
  Keep them to 2–4 columns.
- Use task lists (`- [ ]`) only for steps someone must still do, such as follow-up work or deploy steps. 
  Never for work that is done.
- Use `<kbd>` for keys, footnotes (`[^1]`) for a side remark that would break the flow, and `<sub>` for small print.
- Mention people (`@login`) only when you need them, and say why: "@login, please check the retry logic. 
  You wrote the original." 
  A mention sends a notification.

### Emoji

Emoji are signposts, not decoration. 
Use 0–3 in a description.
Use them only as a fixed marker at the start of a line, a table cell or a summary, and always with the same meaning:

| Emoji | Meaning |
|---|---|
| `:books:` 📚 | Stack, series or project context |
| `:point_right:` 👉 | This PR, in a list of PRs |
| `:mag:` 🔍 | Look closely here |
| `:zap:` ⚡ | Performance |
| `:lock:` 🔒 | Security |
| `:warning:` ⚠️ | Risk, in a table cell (use an alert in prose) |
| `:white_check_mark:` ✅ / `:x:` ❌ | Yes / no, before / after, in a table |

Never put emoji in the title, in headings, or inside a sentence.

### Screenshots

Add screenshots when the change has a visible result: UI, CLI output, a dashboard, a rendered document.
Put before and after side by side in a table, and fix the width so both fit:

~~~markdown
| Before | After |
|---|---|
| <img src="…" width="400"> | <img src="…" width="400"> |
~~~

You cannot upload images with `gh`. Put a hidden placeholder where each image goes, such as `<!-- screenshot: settings page, after -->`, and tell the user which images to drag in.
For text output, use a `text` code block, not a screenshot.

## Series and projects

When the PR is one part of a bigger change (a stack, a numbered series, an epic), the reviewer must see the whole goal before the part.
Open with a context banner:

~~~markdown
> [!NOTE]
> :books: **Part 2 of 3: Rate-limit the public API** ([tracking issue](https://…))
> Part 1 added the limit settings. This PR adds the limiter. Part 3 turns it on for each route.
~~~

The banner says: the overall goal, what came before, what this part adds, and what comes next.
Keep it to three lines.

## Edit an existing description

- Re-fetch the live body first: `gh pr view <n> --json body -q .body`. 
  The user may have edited it on GitHub. 
  Keep their edits that are still true, and say in your report what you kept.
- Write the body to a file and apply it with `gh pr edit <n> --body-file <file>`. 
  Do not pass a long body inline.
- Update the description when the PR changes. 
  A description that no longer matches the code is worse than none.

## Example

~~~markdown
> [!NOTE]
> :books: **Part 2 of 3: Rate-limit the public API** ([tracking issue](https://…))
> Part 1 (#210) added the limit settings. This PR adds the limiter. Part 3 turns it on for each route.

Adds `RateLimiter`, a token-bucket limiter with one bucket per API key. One client can send enough requests to slow the API for all other clients (#198). No route uses the limiter yet.

```mermaid
flowchart TD
    Req[Request] --> MW[Auth middleware]
    MW -.->|part 3| RL["✨ RateLimiter"]
    RL --> H[Route handler]
```

- :mag: Start at `limiter.go`. The refill logic in `take` is the risky part. Two requests at the same time must not both take the last token.
- `mock_clock.go` is generated. Skim it.
- I want a check of the default limits and the error response.

<details>
<summary>Why a token bucket, not a fixed window</summary>

…

</details>

Closes #199
~~~

## Checklist

- [ ] Title follows the repo style and is under ~70 characters
- [ ] Body opens with the lead (or the context banner), with no heading before it
- [ ] A reader understands *why* without opening a linked ticket
- [ ] Multi-PR work has a context banner with the overall goal
- [ ] The visible part fits on one screen
- [ ] A picture is used where it replaces prose, and it is tall and small
- [ ] The reviewer knows where to start and what feedback you want
- [ ] At most one alert besides the banner, and none inside a fold
- [ ] Emoji: 0–3, only as markers, never in the title or headings
- [ ] No test section, unless the reviewer must do special steps to test
- [ ] No diff restated, no generic headings, no hard-wrapped lines
- [ ] Every fold has a specific `<summary>`
- [ ] Simplified Technical English
