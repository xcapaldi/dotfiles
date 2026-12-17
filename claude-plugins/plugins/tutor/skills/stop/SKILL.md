---
name: stop
description: Stop the current tutor session and print the block to continue from.
disable-model-invocation: true
---

# Stop

The learner wants to stop the current tutor activity now.

1. Find the tutor activity that is running in this conversation: explore, learn, practice, build, or review.
   If none is running, say so in one line and stop.
2. Do not ask new questions and do not teach more.
3. Do the close step of that activity: for learn, Close; for practice, End; for explore, print the plan as far as it is agreed; for the others, their Finish step.
   Skip anything in it that asks the learner a question.
4. End with the map and the block of each subject that changed, as `${CLAUDE_PLUGIN_ROOT}/references/block.md` describes.
   Each block must have every check from this session.
