# Starting an open session

1. Check as admin: `/status` in a normal session names no managed source under `Setting sources`, and the organisation has not joined the Development Partner Program (which admin page shows this: unconfirmed).
2. Start it yourself, in a terminal: `org-open` (`bin/org-open`; arguments go to `claude`). It prints the checks of step 1, waits for Enter, then does `ORG_OPEN=1 CLAUDE_CODE_SKIP_PROMPT_HISTORY=1 DISABLE_FEEDBACK_COMMAND=1 CLAUDE_CODE_DISABLE_FEEDBACK_SURVEY=1 exec claude` (no transcript or prompt history on disk; no `/feedback`, `/bug` or `/share`; no survey, whose follow-up can upload the transcript).
3. It reads only the files in `~/org/.agent-open`, one path a line, a folder with a `/` at the end; quit it to close. `hooks/block-org-reads.sh` does the check.

The three Claude Code variables are as documented on 2026-12-29 at code.claude.com/docs/en/env-vars and /data-usage. `ORG_OPEN` is ours. Anthropic's own copy of the session is not affected by any of them.
