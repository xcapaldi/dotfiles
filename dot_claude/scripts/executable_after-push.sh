#!/bin/bash
CMD=$(jq -r '.tool_input.command // empty')

if echo "$CMD" | grep -qE '(^|[;&|(])[[:space:]]*(git( -C ("[^"]*"|[^[:space:]]+))? push|gh stack (push|submit))([[:space:]]|$)' \
  && ! echo "$CMD" | grep -qE -- '--dry-run|--delete'; then
  jq -n --arg msg 'You pushed. If the user asked for a push only, or this is the default branch, ignore this note.
1. If the branch has no PR and the change is complete, open a draft PR now. Give its full URL.
2. Watch the CI run of this commit in the background. Stop at the first failure, or when only checks that a person must start are left. Do not wait for a new review.
3. Fix each failure that this change caused, and push again. If master has the same failure, say so.
4. Write the final report after CI ends. Name each check that did not run. If CI did not start, for example because the PR is a draft, say so and do not wait.' \
    '{hookSpecificOutput:{hookEventName:"PostToolUse",additionalContext:$msg}}'
fi
