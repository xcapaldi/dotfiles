---
name: stop
description: Stop the current tutor session and save where it stopped.
disable-model-invocation: true
allowed-tools: Edit(./.tutor/**)
---

# Stop

The learner wants to stop the current tutor activity now.

1. Find the tutor activity that is running in this conversation: learn, practice, build, or review.
   If none is running, say so in one line and stop.
2. Do not ask new questions and do not teach more.
3. Make sure the workspace has every check from the session.
   Add the ones that are missing.
4. Do the close step of that activity: for learn, step 9 (with the `session` line in Notes and the `stage` in the front matter); for the others, their Finish step.
   Skip anything in it that asks the learner a question.
