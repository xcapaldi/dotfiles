# Tutor: design and methodology

An experiment in using AI to *learn* rather than just *do*.
This was inspired by Matt Pocock's [teach](https://github.com/mattpocock/skills/blob/main/skills/productivity/teach/SKILL.md) skill, Eero Alvar's [learnharness](https://github.com/amosblomqvist/learnharness) and Jane Street's [socratic-tutor](https://github.com/janestreet/agent_skills/blob/master/socratic-tutor/SKILL.md) skill.
`learnharness` is the most sophisticated by far.
This plugin aims to bridge the gap between the skill-based approaches and `learnharness`.
It is designed to work the same in a Claude chat and in Claude Code: what you know is a block of text that you carry from one conversation to the next.
Matt Pocock's `teach` is similar but our implementations and goals slightly differ.

You use three commands:

| Command | Use it when |
|---|---|
| `/tutor:start [what you want]` | Anything to do with learning. Claude reads your request and any block you paste, then starts the right activity. With neither, it suggests a next step. |
| `/tutor:stop` | You want to end the session. Claude prints the block to continue from. Saying "stop" does the same. |
| `/tutor:review <PR>` | You want to learn to review code. Claude Code only. You review the PR first. Then Claude reviews it and explains each finding you missed: the failure, the signal in the diff, the technique that finds it. |

`start` hands off to these internal skills. They do not appear in the `/` menu:

| Skill | What it does |
|---|---|
| `explore` | Agrees on a goal with you, maps the subject, asks a few questions to find the parts you know, and divides the rest into sections. |
| `learn` | Opens one section at a time: researches it, finds where you stand in it, and teaches one reasoning step at a time until you stop. |
| `practice` | Problems that make you recall and apply what you learned, without a prompt. Claims that are due come first. |
| `build` | Claude Code only. You build something yourself. Claude plans the steps, teaches, reviews your diff, and gives hints. It does not write your code. |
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
Next week, paste the block: Claude sees what is due and offers practice.

**A whole subject.** 
`/tutor:start French`. 
Claude maps the subject and divides it into sections, for example from the CEFR A2 "can-do" statements.
A short survey finds the sections you can skip.
Then it opens the first one.
All sections are in one block, so there is one thing to carry, and practice mixes what you learned in all of them. 
Vocabulary and fluency need volume, so Claude points you to `practice`, decks, and communities.

**With your own sources.** 
`/tutor:start the Raft leader election, from ~/papers/raft.pdf and https://github.com/etcd-io/raft`. 
The researcher reads those first. 
They decide the path and the words. 
Each claim links to the page or the lines it came from.

**Learn by building.** 
`/tutor:start teach me while I build a Gleam HTTP server`. 
Paste your blocks for Gleam and HTTP, if you have them.
It says little about what you know and teaches what you do not, before you need it.

## One block, many sections

A big subject has too many claims to research, show, and keep exact at the same time.
So the block has sections, and they have different amounts of detail:

- Sections to come are an outline.
  Their research waits until you open them, because then it can use what you know.
- The open section has everything: sources, checks, and common mistakes.
- Finished sections keep each claim with its level and review date, and drop the rest.

The cuts follow the graph: a section ends where the fewest routes cross, so it depends on little outside itself.
A survey comes before the plan, with 1–2 questions for each section, so you do not study what you can show you know.

You can stay in one conversation or paste the block into a new one at any time.
A new one after each section gives Claude a clean context, without the research and the lessons of the last one.

`progress.md` defines the maps that show where you are.
The bars show levels and no percentage, because "100% passed" on the first day would look like mastery.

## The block

`block.md`, next to this file, defines the block: the goal, the knowledge graph, the glossary, the resources, and notes for one subject.
It is the only record.
There is no folder, no database, and no account of what you know outside the text you keep.
So it works anywhere Claude does, and you can read all of it.

The idea of a state that you paste into a new session comes from Jane Street's `socratic-tutor`.
The dates, routes, and sources are added here: without them, a pasted state cannot say what is due or what you are ready to learn.

## The knowledge graph

The claims of a block are a directed hypergraph.

```text
C3 P(A) P(B given A) = P(B) P(A given B)
  needs C4 + C5
  no 2026-12-02 "thinks P(A given B) = P(B given A)"
  level 0
C4 [base] P(A and B) = P(A) P(B given A)
  ok 2026-12-02 taught
  ok 2026-12-06
  level 2, review 2026-12-09
C5 [base] P(A and B) = P(B and A)
```

**Claims** are the nodes. 
A claim is one short statement that makes sense alone.
`[goal:…]` marks the claims that are the success items of the goal.
`source` links to the exact place it came from.

*Background.* 
Knowledge Space Theory (Doignon & Falmagne) models a subject as a set of *items*. 
Your *knowledge state* is the subset you have mastered. 
The overlay model (Carr & Goldstein) says the same: your knowledge is marked on top of the units of the domain. 
A statement, not a topic, is the unit: "Bayes" is too coarse to show which part you lack. 
A statement can be checked, can be a premise of another, and means the same in every session.

**Routes** are the hyperedges.
`needs C4 + C5` means you need **all** of those claims to get this one (AND).
A claim can have more than one `needs` line. 
Each route is an alternative, and **one** route is enough (OR).

*Background.* 
Gagné's learning hierarchies (1962): a higher skill rests on lower ones that you must hold first. 
Knowledge Space Theory adds *surmise systems*: an item can have several alternative sets of prerequisites, and any one set is enough. 
A route is one such set. Separate links per premise could not say "together", which is why the graph uses hyperedges and not plain edges.

**Checks** are the evidence: one line per check, with the date, ok or not, and a short note.

*Background.* 
Knowledge tracing (Corbett & Anderson, 1995) infers what you know from evidence, one observation at a time. 
The note records the misconception, because conceptual change starts when the specific wrong idea is clear (Posner et al., 1982). 
`learn` makes wrong options from it, and `build` watches for it in your code.

### Level

Each claim has one level, from 0 to 5.

| Level | Meaning | Next review |
|---|---|---|
| 0 | the last check failed | after a lesson |
| 1 | passed in a lesson or a quiz | 1 day later |
| 2 | recalled one time after a delay | 3 days later |
| 3 | recalled two times | 7 days later |
| 4 | recalled three times: the target | 21 days later |
| 5 | recalled four times or more | 60 days later |

A lesson can only give level 1.
You could do it right after the lesson, which can feel like mastery but often fades.
Each level above that needs a recall after a longer wait, so the level is a measure of how well the knowledge lasts.

A claim is **ready to teach** when it is below level 1, and it is a foundation or has a route where every claim is at level 1 or higher.
Knowledge Space Theory calls this the *outer fringe*: what you can learn now.

### How the skills use it

- `explore` writes the goals and the coarse claims of every section.
- `learn` completes the knowledge graph of the open section, the resources, and the glossary, and adds checks as it teaches.
- `practice` adds checks only. It takes the claims that are due first, by their review dates, and asks for answers in your own words.
- `build` reads the blocks you paste to decide how much to help, and adds checks only to claims that exist.
- `review` keeps review techniques in a `code-review` block.
- `anki` and `org-drill` write decks with one card per claim at level 1 or higher.
  Each card carries its claim's ID, so an update can see which claims have no card yet.
  Anki and org-drill keep their own review schedules; nothing comes back into the knowledge graph.

## Why it works this way

The design takes ideas from learning research and simplifies them. 
It does not claim to be a validated model.

**What you already know comes first.** 
"The most important single factor influencing learning is what the learner already knows" (Ausubel, 1968). 
So each section starts by finding where you stand, and skips what you know.

**The knowledge graph is a model of you, not of the subject.** 
In tutoring systems this is an *overlay* student model: your knowledge is marked on top of a map of the domain (Carr & Goldstein, 1977). 
The knowledge graph covers only the path to your goals, not the whole subject.

**A goal grounds every choice.** 
Each subject starts with why you want it, what success looks like, and what is out of scope. 
This, the glossary, the resources with "use for" notes, and the split between knowledge, skills, and wisdom (communities) come from Pocock's `teach` skill.

**Prerequisites with AND and OR.** 
Knowledge Space Theory (Doignon & Falmagne, 1985; 1999) models what a learner can learn next from what they hold. 
Its *surmise systems* let an item have several alternative sets of prerequisites.
That is the route model: claims inside a route are AND, and routes to the same claim are OR. 
"Ready to teach" is close to what the theory calls the *outer fringe*: what you are ready to learn now. 
Gagné's learning hierarchies (1962) are an earlier form of the same idea.

**Do not build on a gap.** 
Mastery learning (Bloom, 1968) moves on only when the current step is secure. 
`learn` repairs a gap before it continues. 
Bloom (1984) reported very large gains for one-to-one tutoring with this approach.
A later review found smaller but still useful gains, about 0.8 standard deviations for human tutors (VanLehn, 2011).
These studies were not about tutors like this one.

**The level is simple on purpose.** 
Bayesian Knowledge Tracing (Corbett & Anderson, 1995) estimates the probability that you know each skill. 
Here the check log decides, and old results are checked again. 
This is less precise but easy to read and to fix by hand.

**Fluency is not storage.** 
Bjork & Bjork (1992) separate *retrieval strength*, how easy something is to recall now, from *storage strength*, how well it is learned. 
Right after a lesson, retrieval is easy, and that feels like mastery.
So a pass in the teaching session gives only level 1.
Each recall after a delay is more evidence of storage, and raises the level by one.
Repeated recall, not one success, is what makes learning last (Karpicke & Roediger, 2008).

**Checks test understanding.** 
Wrong options come from real misconceptions, as in concept inventories such as the Force Concept Inventory (Hestenes, Wells & Swackhamer, 1992). 
Notes record the misconception, because conceptual change starts when the wrong idea is clear (Posner et al., 1982). 
The finish step asks you to explain in your own words, because self-explanation improves understanding (Chi et al., 1989).

**Practice is retrieval, spaced and mixed.** 
Recall from memory improves retention more than reading again (Roediger & Karpicke, 2006).
So `practice` asks open questions: choosing from options is partly recognition. 
Spacing reviews over time helps more than massing them (Cepeda et al., 2006). 
Mixing topics helps you choose the right method (Rohrer & Taylor, 2007).
These are *desirable difficulties* (Bjork, 1994): they feel harder and work better.
Teaching does the opposite on purpose: while you learn something new, difficulty uses up working memory, so `learn` keeps each step easy. 
Each claim has a review date, and the gap grows with each pass that is on time: 1, 3, 7, 21, then 60 days.
Growing gaps are common practice, but these numbers are a simple choice, not a result from research. 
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
- Karpicke, J. D. & Roediger, H. L. (2008). The critical importance of retrieval for learning. *Science*, 319(5865).
- Posner, G. J. et al. (1982). Accommodation of a scientific conception. *Science Education*, 66(2).
- Roediger, H. L. & Karpicke, J. D. (2006). Test-enhanced learning. *Psychological Science*, 17(3).
- Rohrer, D. & Taylor, K. (2007). The shuffling of mathematics problems improves learning. *Instructional Science*, 35.
- VanLehn, K. (2011). The relative effectiveness of human tutoring, intelligent tutoring systems, and other tutoring systems. *Educational Psychologist*, 46(4).
- Wood, D., Bruner, J. S. & Ross, G. (1976). The role of tutoring in problem solving. *J. Child Psychology and Psychiatry*, 17.
- Wozniak, P. (1999). *Effective learning: twenty rules of formulating knowledge.* SuperMemo.

## Limits

- The level comes from the check log. 
  The review gaps are the same for every claim and every learner.
- Nothing checks a block except Claude. 
  Claims that say the same thing in other words can end up twice; `block.md` says how to merge them.
- A section is meant for about 5–12 claims.
  Bigger subjects get more sections, and only one is open at a time.
- You keep the newest block.
  If you lose it, the progress is lost, unless you still have the conversation.
  Claude cannot remind you that practice is due until you paste it, so put the next review date in your calendar.
- Anki and org-drill results do not come back into the block.
- Conversations do not share data.
  Only what you paste moves between them.
