---
name: digest
description: Email the user one digest of the day's news and their LinkedIn feed - what was read, why it matters to them and what to apply
argument-hint: "(no arguments: it reads the sources as they are now)"
allowed-tools: Bash(.claude/scripts/digest.sh *), Read
---

1. Run `.claude/scripts/digest.sh run` in the background: it takes longer
   than a foreground command may.
2. Report the result. On exit 0, give the send line from
   `.claude/digest/digest.last`. On any other, give the last `Not sent:` line
   of `.claude/digest/digest.log`; the script has already opened a note.
   A LinkedIn login wall is cleared by the user running
   `! ~/.claude/scripts/playwright_login.sh https://www.linkedin.com/login`.
