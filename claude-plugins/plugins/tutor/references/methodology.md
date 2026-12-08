# Tutor: design and methodology

An experiment in using AI to *learn* rather than just *do*.
This was inspired by Matt Pocock's [teach](https://github.com/mattpocock/skills/blob/main/skills/productivity/teach/SKILL.md) skill, Eero Alvar's [learnharness](https://github.com/amosblomqvist/learnharness) and Jane Street's [socratic-tutor](https://github.com/janestreet/agent_skills/blob/master/socratic-tutor/SKILL.md) skill.
`learnharness` is the most sophisticated by far.
This plugin aims to bridge the gap between the skill-based approaches and `learnharness` and it tailored toward use with Claude Code.
Matt Pocock's `teach` is similar but our implementations and goals slightly differ.

You use two commands:

| Command | Use it when |
|---|---|
| `/tutor:start [what you want]` | Anything to do with learning. Claude reads what you have learned in this folder and your request, then starts the right activity. With no request, it suggests the best next step: practice that is due, the topic in progress, a review of the open PR on your branch, or something new. |
| `/tutor:review <PR> [--show]` | You want to learn to review code. You review the PR first. Then Claude reviews it and explains each finding you missed: the failure, the signal in the diff, the technique that finds it. |

`start` hands off to these internal skills. They do not appear in the `/` menu:

| Skill | What it does |
|---|---|
| `learn` | Agrees on a goal with you, maps the path to it, finds where you stand, and teaches one reasoning step at a time. A subject that is too big becomes an area with sub-topics. |
| `practice` | 5–8 problems that make you recall and apply what you learned, without a prompt. |
| `build` | You build something yourself. Claude plans the steps, teaches, reviews your diff, and gives hints. It does not write your code. |
| `anki` | Writes a file you import into Anki with **File → Import**. |
| `org-drill` | Writes an org file for `M-x org-drill`. |

There is also an internal `researcher` agent whose job to read sources you provide and then do it's own rearch.
It returns claims, terms and sources with reference links.

## Examples

**In a repo, no goal.** 
Run `/tutor:start` in a checkout of an unfamiliar service. 
Claude looks at the code and offers: how the service is built, the languages it uses, or a technique it depends on, such as Temporal workflows.

**A topic.** 
`/tutor:start how A* finds shortest paths`. 
Claude asks why you want it, maps the path to it, checks what you know, and teaches from there. 
Next week, `/tutor:start` suggests practice: it asks you to recall it, and mixes in older topics.

**A whole subject.** 
`/tutor:start French`. 
Claude explains that this is too big for one knowledge graph and makes it an area with 3–8 sub-topics, for example from the CEFR A2 "can-do" statements. 
Each sub-topic has its own knowledge graph. 
Vocabulary and fluency need volume, so Claude points you to `practice`, decks, and communities.

**With your own sources.** 
`/tutor:start the Raft leader election, from ~/papers/raft.pdf and https://github.com/etcd-io/raft`. 
The researcher reads those first. 
They decide the path and the words. 
Each claim links to the page or the lines it came from.

**Learn by building.** 
`/tutor:start teach me while I build a Gleam HTTP server`. 
Claude looks for what you know about Gleam and HTTP in the workspace.
It says little about what you hold and teaches what you do not, before you need it.

## The workspace

The workspace is `.tutor/` in the folder where you start Claude Code. 
Start it in a new folder to learn a subject, in a repo to learn about that repo, or in your home folder for anything else (`~/.tutor/`).

Each topic is two files with the same name: `.tutor/a-star.md` and `.tutor/a-star.json`.
The `.md` holds the goal, the glossary, the resources, and notes for that topic.
The `.json` holds its knowledge graph, so tools such as `jq` and JSON Schema validators can check it directly.
A subject too big for one topic becomes a folder: `.tutor/french/french.md` for what the sub-topics share, and two files per sub-topic.

Workspaces do not share data. What you learned in one folder is not visible in
another.
This is fundamentally different from the `learnharness` approach.

## The knowledge graph

A topic's `.json` file is a directed hypergraph in [JSON Graph Format](http://jsongraphformat.info/) (JGF) v2.1.
`knowledge-graph.schema.json`, next to this file, is a stricter profile of JGF, so every file that is valid there is also valid JGF.
After every Write or Edit of a `.tutor/**/*.json` file, a plugin hook (`hooks/validate_graph.py`) checks it: that it parses, that it matches that schema, and that every route names existing claims.
On failure it sends the errors back to Claude to fix.
The hook is a Python script with only the standard library, run with `uv run --script`, so it works on macOS, Linux, and Windows.

```json
{
  "graph": {
    "id": "probability",
    "directed": true,
    "type": "tutor-knowledge-graph",
    "nodes": {
      "C3": {
        "label": "P(A) P(B given A) = P(B) P(A given B)",
        "metadata": {
          "checks": [{ "date": "2026-12-02", "ok": false, "note": "thinks P(A given B) = P(B given A)" }]
        }
      },
      "C4": {
        "label": "P(A and B) = P(A) P(B given A)",
        "metadata": {
          "foundation": true,
          "checks": [
            { "date": "2026-12-02", "ok": true, "taught": true },
            { "date": "2026-12-06", "ok": true }
          ]
        }
      },
      "C5": { "label": "P(A and B) = P(B and A)", "metadata": { "foundation": true } }
    },
    "hyperedges": [
      { "source": ["C4", "C5"], "target": ["C3"], "relation": "needs" }
    ]
  }
}
```

**Claims** are the nodes. 
A claim's `label` is one short statement that makes sense alone. 
`metadata.goal` marks the claims that are the "success looks like" items of the goal section. 
`metadata.source` links to the exact place it came from.

*Background.* 
Knowledge Space Theory (Doignon & Falmagne) models a subject as a set of *items*. 
Your *knowledge state* is the subset you have mastered. 
The overlay model (Carr & Goldstein) says the same: your knowledge is marked on top of the units of the domain. 
A statement, not a topic, is the unit: "Bayes" is too coarse to show which part you lack. 
A statement can be checked, can be a premise of another, and means the same in every session.

**Routes** are the hyperedges. 
A route with `source: [C4, C5]` and `target: [C3]` means you need **all** of those claims to get this one (AND). 
A claim can be the target of more than one route. 
Each route is an alternative, and **one** route is enough (OR).

*Background.* 
Gagné's learning hierarchies (1962): a higher skill rests on lower ones that you must hold first. 
Knowledge Space Theory adds *surmise systems*: an item can have several alternative sets of prerequisites, and any one set is enough. 
A route is one such set. Separate links per premise could not say "together", which is why the graph uses hyperedges and not plain edges.

**Checks** are the evidence, in `metadata.checks`: one entry per check, with the date, ok or not, and a short note.

*Background.* 
Knowledge tracing (Corbett & Anderson, 1995) infers what you know from evidence, one observation at a time. 
The note records the misconception, because conceptual change starts when the specific wrong idea is clear (Posner et al., 1982). 
`learn` makes wrong options from it, and `build` watches for it in your code.

### Status

| Status | Meaning |
|---|---|
| unchecked | in the knowledge graph, not checked yet |
| gap | the last check failed |
| learned | passed, but only in the session that taught it, or only self-reported |
| held | passed again on a later day |

`learned` is fluency: you could do it right after the lesson, which can feel like mastery but often fades. 
`held` is storage: it came back after time. Only practice on a later day turns `learned` into `held`.

A claim is **ready to teach** when it is not learned or held, and it is a foundation or has a route where every claim is learned or held. 
Knowledge Space Theory calls this the *outer fringe*: what you can learn now.

### How the skills use it

- `learn` writes the goal, the knowledge graph, the resources, and the glossary, and adds checks as it teaches.
- `practice` adds checks only. It takes `learned` claims first, then gaps, then `held` claims checked longest ago.
- `build` reads the knowledge graphs of the workspace to decide how much to help, and adds checks only to claims that exist.
- `review` keeps review techniques in a `code-review` topic.
- `anki` and `org-drill` write decks next to a topic's files (`<topic>.anki.txt`, `<topic>.drill.org`), with one card per `learned` or `held` claim.
  Each card carries its claim's ID, so `start` and `learn` can see which claims have no card yet, remind you to review a deck, and offer to update it.
  Anki and org-drill keep their own review schedules; nothing comes back into the knowledge graph.

## Why it works this way

The design takes ideas from learning research and simplifies them. 
It does not claim to be a validated model.

**What you already know comes first.** 
"The most important single factor influencing learning is what the learner already knows" (Ausubel, 1968). 
So each session starts by finding where you stand, and skips what you hold.

**The knowledge graph is a model of you, not of the subject.** 
In tutoring systems this is an *overlay* student model: your knowledge is marked on top of a map of the domain (Carr & Goldstein, 1977). 
The knowledge graph covers only the path to the goals of one topic, not the whole subject.

**A goal grounds every choice.** 
Each topic starts with why you want it, what success looks like, and what is out of scope. 
This, the glossary, the resources with "use for" notes, and the split between knowledge, skills, and wisdom (communities) come from Pocock's `teach` skill.

**Prerequisites with AND and OR.** 
Knowledge Space Theory (Doignon & Falmagne, 1985; 1999) models what a learner can learn next from what they hold. 
Its *surmise systems* let an item have several alternative sets of prerequisites.
That is the route model: claims inside a route are AND, and routes to the same claim are OR. 
"Ready to teach" is close to what the theory calls the *outer fringe*: what you are ready to learn now. 
Gagné's learning hierarchies (1962) are an earlier form of the same idea.

**Do not build on what is not held.** 
Mastery learning (Bloom, 1968) moves on only when the current step is secure. 
`learn` repairs a gap before it continues. 
One-to-one tutoring with this approach showed very large gains over classroom teaching (Bloom, 1984).

**Status is simple on purpose.** 
Bayesian Knowledge Tracing (Corbett & Anderson, 1995) estimates the probability that you know each skill. 
Here the check log decides, and old results are checked again. 
This is less precise but easy to read and to fix by hand.

**Fluency is not storage.** 
Bjork & Bjork (1992) separate *retrieval strength*, how easy something is to recall now, from *storage strength*, how well it is learned. 
Right after a lesson, retrieval is easy, and that feels like mastery.
So a pass in the teaching session only counts as `learned`. 
A pass on a later day counts as `held`.

**Checks test understanding.** 
Wrong options come from real misconceptions, as in concept inventories such as the Force Concept Inventory (Hestenes, Wells & Swackhamer, 1992). 
Notes record the misconception, because conceptual change starts when the wrong idea is clear (Posner et al., 1982). 
The finish step asks you to explain in your own words, because self-explanation improves understanding (Chi et al., 1989).

**Practice is retrieval, spaced and mixed.** 
Recall from memory improves retention more than reading again (Roediger & Karpicke, 2006). 
Spacing reviews over time helps more than massing them (Cepeda et al., 2006). 
Mixing topics helps you choose the right method (Rohrer & Taylor, 2007).
These are *desirable difficulties* (Bjork, 1994): they feel harder and work better.
Teaching does the opposite on purpose: while you learn something new, difficulty uses up working memory, so `learn` keeps each step easy. 
The workspace does only rough spacing. 
Anki and org-drill do it properly for facts.

**Hints are the smallest that help.** 
`build`, `practice`, and `review` give hints from a question, to the idea, to the first step. 
This is scaffolding (Wood, Bruner & Ross, 1976): the tutor gives only the help that the learner cannot do without yet.

**Make expert thinking visible.** 
`review` explains the signal and the technique behind each finding, not only the bug. 
Cognitive apprenticeship (Collins, Brown & Newman, 1989) teaches skills by making the expert's hidden process explicit.

**Good flashcards are small.** 
One fact per card, recall over recognition (Wozniak, *20 rules of formulating knowledge*, 1999).

**Big goals need levels.** 
Language milestones use the CEFR "can-do" statements (Council of Europe, 2001).

### References

- Ausubel, D. P. (1968). *Educational Psychology: A Cognitive View.*
- Bjork, R. A. & Bjork, E. L. (1992). A new theory of disuse and an old theory of stimulus fluctuation. In *From Learning Processes to Cognitive Processes.*
- Bjork, R. A. (1994). Memory and metamemory considerations in the training of human beings.
- Bloom, B. S. (1968). Learning for mastery. *Evaluation Comment*, 1(2).
- Bloom, B. S. (1984). The 2 sigma problem. *Educational Researcher*, 13(6).
- Carr, B. & Goldstein, I. (1977). Overlays: a theory of modelling for computer aided instruction. MIT AI Memo 406.
- Cepeda, N. J. et al. (2006). Distributed practice in verbal recall tasks. *Psychological Bulletin*, 132(3).
- Chi, M. T. H. et al. (1989). Self-explanations. *Cognitive Science*, 13(2).
- Collins, A., Brown, J. S. & Newman, S. E. (1989). Cognitive apprenticeship.
- Corbett, A. T. & Anderson, J. R. (1995). Knowledge tracing. *User Modeling and User-Adapted Interaction*, 4(4).
- Council of Europe (2001). *Common European Framework of Reference for Languages.*
- Doignon, J.-P. & Falmagne, J.-C. (1985). Spaces for the assessment of knowledge. *Int. J. Man-Machine Studies*, 23. And (1999) *Knowledge Spaces.*
- Gagné, R. M. (1962). The acquisition of knowledge. *Psychological Review*, 69(4).
- Hestenes, D., Wells, M. & Swackhamer, G. (1992). Force Concept Inventory. *The Physics Teacher*, 30.
- Posner, G. J. et al. (1982). Accommodation of a scientific conception. *Science Education*, 66(2).
- Roediger, H. L. & Karpicke, J. D. (2006). Test-enhanced learning. *Psychological Science*, 17(3).
- Rohrer, D. & Taylor, K. (2007). The shuffling of mathematics problems improves learning. *Instructional Science*, 35.
- Wood, D., Bruner, J. S. & Ross, G. (1976). The role of tutoring in problem solving. *J. Child Psychology and Psychiatry*, 17.
- Wozniak, P. (1999). *Effective learning: twenty rules of formulating knowledge.* SuperMemo.

## Limits

- Status comes from the check log. 
  There is no model of forgetting beyond "check an old `held` again".
- Nothing enforces the file format. 
  Claude writes it by hand and can make mistakes. 
  Claims that say the same thing in other words can end up twice; the workspace format says how to merge them.
- A knowledge graph is meant for about 30 claims. 
  Bigger subjects become areas.
- Anki and org-drill results do not come back into the workspace.
- Workspaces do not share data, and they stay on one machine.
