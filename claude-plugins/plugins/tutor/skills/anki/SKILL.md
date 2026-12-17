---
name: anki
description: Make an Anki deck as a text file the user imports into Anki. Use when the user asks for Anki cards or an Anki deck, for example "make me an Anki deck to practice this".
argument-hint: "[what the deck is for]"
user-invocable: false
---

# Anki deck

Request from the user: $ARGUMENTS

Write an Anki import file. 
Anki is an external tool. 
Nothing comes back from it.

## 1. Material

The material is what the user points at: this conversation, a file, a URL, or a topic. 
If it is only a topic, choose the content yourself and verify facts you are not sure of. 
If the scope or the size is not clear, ask one short question. 
Else choose: about 20–40 notes for a topic, fewer for a small text.

If the deck is for a subject learned with the tutor, the material is its block (see `${CLAUDE_PLUGIN_ROOT}/references/block.md`).
Make notes for claims at level 1 or higher, and for glossary terms.
If the user names a section, use only that one.
Do not make notes for gaps or for claims not yet taught.

## 2. Cards

Follow the rules for good cards in `${CLAUDE_PLUGIN_ROOT}/references/cards.md`. 
Choose the note type for each note:

| Note type | Fields | Use for |
|---|---|---|
| `Basic` | Front, Back | one question, one answer |
| `Basic (and reversed card)` | Front, Back | pairs to learn in both directions, such as vocabulary |
| `Basic (type in the answer)` | Front, Back | spelling that must be exact |
| `Cloze` | Text, Back Extra | a fact in context; `{{c1::hidden}}`, `{{c1::hidden::hint}}` |

## 3. File

- In Claude Code, write the deck to the current folder, or to the path the user gives.
- In a chat, give the deck as a file to download, or in a code block if you cannot make files.
- The name of a deck for a subject is the subject, for example `french.anki.txt`. A deck for one section adds it: `french-passe-compose.anki.txt`.
  Any other deck gets a short slug.
- If the user has a deck for this subject already, ask for that file and update it.

GUIDs are stable:

- A note made from a claim has the GUID `<subject>-C<n>`, for example `french-C2`, in every deck.
  A second note for the same claim adds a suffix: `french-C2-b`.
- A note made from a glossary term has the GUID `<subject>-term-<term-slug>`.
- Other notes get a short slug: the deck prefix plus a word from the front.

If the file exists, update it: keep the GUID of each note that stays, and add notes for new claims and terms.
A new import then updates notes and keeps their review history.

```
#separator:tab
#html:true
#deck:French::Verbs
#guid column:1
#notetype column:2
#tags column:5
fr-verb-aller	Basic (and reversed card)	aller	to go<br><i>je vais, tu vas, il va</i>	french verb
fr-verb-pres-1	Cloze	Demain, je {{c1::vais::aller}} au marché.	futur proche	french verb
```

- One note per line. 
  Columns after GUID and note type are the fields in order, then tags. 
  Leave a field empty when the note type has fewer fields.
- A GUID is a short, stable slug. 
  It must be unique in the file.
- Fields are HTML. 
  Escape `&`, `<`, `>` in text. 
  Use `<br>` for a line break.
  Never put a tab or a newline in a field.
- Use `::` in the deck name for subdecks.

## 4. Report

Give the path, the number of notes, and 2–3 sample notes. 
Tell the user to import with **File → Import** and to keep the default for existing notes (update).
