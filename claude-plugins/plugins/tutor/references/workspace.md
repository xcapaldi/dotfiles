# Tutor workspace

The tutor keeps its state in markdown files, one file per topic. 
They are a working record for Claude, not documents for the learner.

## Location

The workspace is `.tutor/` in the folder where Claude Code was started (`${CLAUDE_PROJECT_DIR}`). 
There is one workspace per folder. It can be a new folder for learning, a repo checkout, or the home folder.

Use the Read, Write, Edit, and Glob tools on these files. \
Write creates folders as needed. 
Change git settings for `.tutor/` only as `start` describes, after the user agrees.

## Layout

```
.tutor/
├── a-star.md                 a topic: goal, glossary, resources, notes
├── a-star.json               its knowledge graph
├── a-star.anki.txt           optional: its Anki deck
├── a-star.drill.org          optional: its org-drill deck
└── french/                   an area: a subject too big for one topic
    ├── french.md             the area file (no .json)
    ├── passe-compose.md      a sub-topic
    ├── passe-compose.json
    ├── ordering-food.md      a sub-topic
    └── ordering-food.json
```

- A **topic** is two files with the same name: `<topic>.md` for the prose and `<topic>.json` for the knowledge graph. 
  It fits in a few sessions: about 30 claims or fewer.
- An **area** is a folder with an area file of the same name, `<area>.md`, and the files of its sub-topics. 
  An area file has no `.json`. 
  Areas do not nest.
- File and folder names are short, lowercase, with dashes.
- To list topics, Glob `.tutor/**/*.json`. 
  There is no index file: progress comes from the checks in each graph.
- When a topic grows past about 30 claims, split it: make a folder for it, turn its `.md` into the area file, and move its claims into sub-topic files.

## Topic file: `<topic>.md`

```markdown
---
topic: french/passe-compose
area: french
stage: teaching
---

# Goal
- Why: talk with my partner's family about what we did on holiday.
- Success: tell a short story in the past; ask someone what they did.
- Constraints: 20 minutes a day.
- Out of scope: the passé simple, written French.

# Glossary
**Auxiliary**: the verb (avoir or être) that forms the passé composé with the past participle.
_Avoid_: helper verb

# Resources
## Knowledge
- [Title](link) — what it covers. Use for: when to reach for it.
## Wisdom
- [Community](link) — where to practice with people. Use for: …
## Gaps
- {An area the goal needs that has no good source yet}

# Notes
- Prefers examples first, then the rule.
- 2026-12-02 research: what was researched, and why.
- 2026-12-02 session: placement; checked C2, C3, C5
- 2026-12-03 session: teaching; taught C3, C4; next: C6
- 2026-12-03 project: write a postcard about last weekend (uses C1, C3)
```

The sections are always in this order, with these headings. 
A section can be empty but stays in the file. 
The knowledge graph is not in this file: it is in `<topic>.json` next to it.

**Front matter.** `topic` is the path of the file under `.tutor/` without `.md`. `area` is present only for a sub-topic.
`stage` is `placement` while the first quiz of the topic is not finished, and `teaching` after it.
An area file has no `stage`.

### Goal

- Why: the real outcome the learner wants, not "to understand X".
- Success: things the learner will be able to do, that can be checked. 
  Each one is a goal claim in the knowledge graph.
- Constraints: time, prior commitments, how they like to learn.
- Out of scope: nearby topics the learner does not want now.

Concrete over abstract: "debug a split-brain in our cluster" beats "learn Raft". 
If the learner cannot say why, ask before you write anything. 
Keep it short. 
Update it when the goal moves, and say so in Notes.

### Glossary

- Add a term only after the learner uses it correctly.
- Pick one word per concept. List the others under `_Avoid_`.
- Define what the term is, in one or two sentences, using glossary terms.
- Use these terms in claims, checks, and teaching. 
  Update a definition when understanding grows.

### Resources

- High-trust sources only. 
  Annotate every entry with "use for". 
  Remove sources that were wrong or do not serve the goal.
- Wisdom is optional. 
  If the learner does not want communities, write that here.

### Notes

The learner's preferences, a short research log (date, what was researched, why), and goal changes with the reason.

Two kinds of line have a fixed form, so a new session can pick up where the last one stopped:

- `- <date> session: <stage>; taught C4, C5; next: C7`, at the end of each session.
  In the placement, `checked` replaces `taught`.
- `- <date> project: <what to build> (uses C4, C7)`, for each project suggested to the learner.

## Area file

The area file has the same front matter and sections as `<topic>.md`, and adds `# Sub-topics` after the Goal. 
An area has no knowledge graph:

```markdown
---
topic: french/french
---

# Goal
- Why: …
- Success: hold a simple conversation with my partner's family (CEFR A2).

# Sub-topics
1. passe-compose — talk about past events
2. ordering-food — order in a restaurant and ask questions

# Glossary
# Resources
# Notes
```

- Sub-topics are listed in the order to learn them, 3–8 of them, each concrete and checkable.
- The Glossary and Resources of the area apply to every sub-topic. 
  Put a term or source there when more than one sub-topic uses it.

## Knowledge graph: `<topic>.json`

The file is a directed hypergraph in JSON Graph Format (JGF) v2.1, and nothing else. 
Its exact shape is in `${CLAUDE_PLUGIN_ROOT}/references/knowledge-graph.schema.json`, a stricter profile of JGF: every valid file is also valid JGF.

```json
{
  "graph": {
    "id": "french/passe-compose",
    "directed": true,
    "type": "tutor-knowledge-graph",
    "nodes": {
      "C1": {
        "label": "Tell a short story about a past weekend in the passé composé.",
        "metadata": { "goal": "skill" }
      },
      "C2": {
        "label": "Verbs of motion such as aller and venir take être in the passé composé.",
        "metadata": {
          "foundation": true,
          "source": "https://example.org/grammar/passe-compose#etre",
          "checks": [
            { "date": "2026-12-02", "ok": false, "note": "uses avoir with aller" },
            { "date": "2026-12-03", "ok": true, "taught": true }
          ]
        }
      },
      "C3": {
        "label": "With être, the past participle agrees with the subject: elle est allée."
      }
    },
    "hyperedges": [
      { "source": ["C2", "C3"], "target": ["C1"], "relation": "needs" },
      { "source": ["C2"], "target": ["C3"], "relation": "needs" }
    ]
  }
}
```

**Graph:** `id` is the topic (the `topic` of the front matter in `<topic>.md`). 
`directed` is `true`. 
`type` is `tutor-knowledge-graph`. 
`nodes` holds the claims and `hyperedges` holds the routes. 
An empty graph has `"nodes": {}` and `"hyperedges": []`.

**Claims** are the nodes.

- The key is the ID: `C1`, `C2`, … IDs count up in the file. 
  Never reuse an ID.
- `label` is the claim: one short statement that makes sense without the conversation.
- `metadata.goal` (`concept` or `skill`) marks a success item of the Goal.
  `concept` is understanding. 
  `skill` is something to do fluently; its volume comes from practice and decks.
- `metadata.foundation: true` marks a claim that does not follow from others.
- `metadata.source` is a link to the exact place: a URL with an anchor, a file with lines, a book with chapter and page.

**Routes** are the hyperedges, with `"relation": "needs"`.

- `source` lists the claims that are **all** needed (AND). 
  `target` holds the one claim they give.
- A claim can be the target of more than one route. 
  Each route is an alternative, and **one** route is enough (OR).
- A claim in another topic is written `<topic>:C<n>` in `source`, for example
  `go-concurrency:C7` or `french/basics:C9`. 
  `target` is always a claim of this graph.
- Do not make a route between two goals.

**Checks** are `metadata.checks`, oldest first:

- `date` (`YYYY-MM-DD`) and `ok` (true or false) are required.
- `taught: true` marks a check made in the session that taught the claim.
- `selfReported: true` marks a claim the learner says they know, not checked.
- `note` is short: the misconception, or the reasoning that showed understanding.

**Status** (from the checks)

| Status | Rule |
|---|---|
| unchecked | no checks |
| gap | the last check is `fail` |
| learned | the last check is `ok`, but no `ok` came on a later day than the first check, or it is only `selfReported` |
| held | the last check is `ok`, and an `ok` came on a later day than the first check |

`learned` is fluency: it may not last. 
`held` is storage: it came back after time.
Confirm an old `held` with one quick check before you build on it.

**Ready to teach** (the next step): a claim that is not `learned` or `held`, and is a foundation, or has a route where every claim is `learned` or `held`.

**Duplicates:** If two claims say the same thing, keep one. 
Move the checks of the other into it, in date order. 
Change every reference to the removed ID in routes, also in other topics. 
Delete the removed node.

## Decks

A topic can have flashcard decks next to its files:

- `<topic>.anki.txt`: an Anki import file, made by the `anki` skill.
- `<topic>.drill.org`: an org-drill file, made by the `org-drill` skill.

A deck belongs to a topic when its name starts with the topic's name.
Cards made from a claim carry the claim's ID: the Anki GUID `<topic>-C<n>` (`/` replaced by `-`), or the org property `:CLAIM: <topic>:C<n>`.
Compare those IDs with the claims that are `learned` or `held` to see which claims have no card yet.

A deck that belongs to no topic is `.tutor/<deck-slug>.anki.txt` or `.tutor/<deck-slug>.drill.org`.

Anki and org-drill keep their own review schedules.
Nothing from them comes back into the knowledge graph.

## Editing

- Read both files of a topic before you change them. 
  They are small.
- Change small, unique blocks with Edit: one node, one check, one route, one entry. 
  Do not rewrite a whole file.
- Create a new topic's `.json` with an empty graph: `"nodes": {}` and `"hyperedges": []`.
- Keep the JSON valid: commas between items, none after the last, double quotes.
- A hook checks each `.json` after every Write or Edit: that it parses, that it matches the schema, and that every route names claims that exist. 
  If it reports an error, fix the file before you do anything else.
- Write to the file as each step resolves. 
  Do not batch writes to the end.
