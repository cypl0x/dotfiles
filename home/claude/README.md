# Claude Code

`home/claude.nix` links from here:

- `~/.claude/CLAUDE.md`: `CLAUDE.common.md` plus `CLAUDE.<host>.md`.
- `~/.claude/hooks/`: the four scripts.

`~/.claude/settings.json` is written by Claude Code itself and is not
managed. It names the scripts once (merge, do not replace):

```json
{
  "statusLine": { "type": "command", "command": "$HOME/.claude/hooks/statusline.sh" },
  "hooks": {
    "PostToolUse": [
      { "hooks": [{ "type": "command", "command": "$HOME/.claude/hooks/context-watch.sh", "timeout": 10 }] },
      { "matcher": "Edit|Write|MultiEdit|NotebookEdit",
        "hooks": [{ "type": "command", "command": "$HOME/.claude/hooks/trace-edit.sh", "timeout": 5 }] }
    ],
    "PreCompact": [
      { "hooks": [{ "type": "command", "command": "$HOME/.claude/hooks/precompact.sh", "timeout": 10 }] }
    ]
  }
}
```

How they work together: the status line is the only place Claude Code tells
how much context is left, so `statusline.sh` saves that number per session.
A session without a status line (run through the SDK, as from Emacs) is
measured from its transcript instead: what the last answer used, against
`CLAUDE_AUTOCOMPACT_WINDOW` (400000 unless set).
`context-watch.sh` runs after every tool call; at 15 % or less
(`CLAUDE_CONTEXT_WARN_PERCENT`) it tells the model once to wrap up and to
write its notes for the summary to a file, and sends a notification that
stays. `precompact.sh` prints general instructions and those notes; Claude
Code uses what it prints as instructions for the summary. An automatic
compaction that comes before the notes exist is put off, three times at most.

`trace-edit.sh` is apart from those: after a tool that writes a file itself
(Edit, Write) it tells the running Emacs which file the session wrote and
what it added, and Emacs marks that text as the agent's (`familiar-trace.el`
in `home/doom/lisp/familiar`). Without an Emacs server it does nothing.
