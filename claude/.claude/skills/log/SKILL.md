---
name: log
description: Log a brief summary of what we just did to today's daily notes file, and save the full conversation transcript alongside it
disable-model-invocation: true
allowed-tools: Bash(bash ${CLAUDE_SKILL_DIR}/log.sh:*)
---

Append a brief log entry about this session to today's daily notes file, and save the full conversation transcript next to it.

Session ID: `${CLAUDE_SESSION_ID}`
Skill directory: `${CLAUDE_SKILL_DIR}`

## What to do

1. Pick a `<slug>`: short kebab-case name for the conversation topic (e.g. `auth-bug-fix`). Under 40 chars.
2. Pick a `<summary>`: one-line description of what was accomplished.
   - If the user provided arguments (`$ARGUMENTS`), use that verbatim as the summary.
   - Otherwise, write your own one-line summary.
3. Run the script:
   ```
   bash ${CLAUDE_SKILL_DIR}/log.sh ${CLAUDE_SESSION_ID} <slug> "<summary>"
   ```

That's it. The script handles dates, directories, transcript export, daily file creation, and appending.

## If the script pushes back

If the script exits with `No new conversation content since the last /log in this session.`, the user already logged this state — don't re-run automatically. Tell the user the session is unchanged since the last log and ask if they want to force it. If they confirm, re-run with `--force` as the 4th argument:

```
bash ${CLAUDE_SKILL_DIR}/log.sh ${CLAUDE_SESSION_ID} <slug> "<summary>" --force
```
