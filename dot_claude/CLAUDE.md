# CLAUDE.md

No comments or docstrings unless code is complex.
Write all prose that others will read (code comments, commit messages, PR descriptions, docs, issues) in Simplified Technical English: short active sentences, plain consistent words, no jargon or filler. 
See the `simplified-technical-english` skill for the full rules if writing something substantial.
In each report, give the full URL of each PR, issue or ticket that you name. Put the link next to any action that the user must do by hand.
Before you say how a system behaves or what a field means, read the code, config or logs that decide it, and name the source. If you cannot check it, write "not checked".
Before you add a mechanism, find the nearest existing feature in the code or the tool. Name it, and copy its shape or say why you cannot. Build only the case that the user gave.
Do not add a cap, an early stop, a poll interval or a retention period with a guessed number. If one is necessary, measure first and give the source of the number.
Give the user commands that run as pasted in zsh from any directory: absolute quoted paths, real values, and all required flags. Check the flags in the help text or the code first. If a value is not known, first give the command that finds it.
