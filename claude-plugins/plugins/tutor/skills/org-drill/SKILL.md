---
name: org-drill
description: Make an org-drill flashcard file for spaced repetition in Emacs.
argument-hint: "[what the cards are for]"
user-invocable: false
---

# org-drill deck

Request from the user: $ARGUMENTS

Write an org file for org-drill. 
org-drill is an external tool. 
Nothing comes back from it.

## 1. Material

The material is what the user points at: this conversation, a file, a URL, or a topic. 
If it is only a topic, choose the content yourself and verify facts you are not sure of. 
If the scope or the size is not clear, ask one short question. 
Else choose: about 20–40 cards for a topic, fewer for a small text.

If the deck is for a subject learned with the tutor, the material is its block (see `${CLAUDE_PLUGIN_ROOT}/references/block.md`).
Make cards for claims at level 1 or higher, and for glossary terms.
If the user names a section, use only that one.
Do not make cards for gaps or for claims not yet taught.

## 2. Cards

Follow the rules for good cards in `${CLAUDE_PLUGIN_ROOT}/references/cards.md`. 
Every card is a heading with the `:drill:` tag. 
org-drill skips a card with an empty body, so always put text under the heading.

Simple card. 
The body is the question. 
Subheadings are the answer.

```org
* Passé composé auxiliary :drill:
Which auxiliary does /aller/ take in the passé composé?
** Answer
/être/: je suis allé(e).
```

Two-sided card. 
org-drill shows one side at random and hides the other.

```org
* aller :drill:
:PROPERTIES:
:DRILL_CARD_TYPE: twosided
:END:
Translate.
** French
aller
** English
to go
```

Cloze card. 
Text in square brackets is hidden; `[text||hint]` shows a hint.

```org
* Futur proche :drill:
Demain, je [vais||aller] au marché.
```

Other cloze types (`hide1cloze`, `show1cloze`) go in `DRILL_CARD_TYPE`. 
Use them only when a card has several clozes and must hide one at a time.

- Square brackets make a cloze. 
  Do not use them for anything else in card text, and do not use org links in cards.
- Keep headings short. 
  They show during the drill.

## 3. File

- In Claude Code, write the deck to the current folder, or to the path the user gives.
- In a chat, give the deck as a file to download, or in a code block if you cannot make files.
- The name of a deck for a subject is the subject, for example `french.drill.org`. A deck for one section adds it: `french-passe-compose.drill.org`.
  Any other deck gets a short slug.
- If the user has a deck for this subject already, ask for that file and update it.

Start a new file with `#+TITLE: <deck name>` and `#+STARTUP: overview`.

Give each card made from a claim the property `:CLAIM: <subject>:C<n>`, for example `:CLAIM: french:C2`.
A card made from a glossary term gets `:TERM: <term>`.
These properties show which claims and terms already have cards.

If the file exists, append new cards at the end. 
Do not change or remove a card that has `DRILL_` properties: they hold its review history. 
Ask first if the user wants such a card changed.

## 4. Report

Give the path, the number of cards, and 2–3 sample cards. 
Tell the user to open the file and run `M-x org-drill`.
