#!/usr/bin/env bash
# Claude Code PreCompact hook: what it prints becomes instructions for the
# summary.  The model's own notes (written when context-watch.sh warned it)
# go first; without them a general list.
#
# An automatic compaction that comes after the warning but before the notes
# exist is put off (exit 2), at most three times per session, so the model
# can finish writing them.
set -u
input=$(cat)
sid=$(jq -r '.session_id // empty' <<<"$input" 2>/dev/null)
trigger=$(jq -r '.trigger // empty' <<<"$input" 2>/dev/null)
run=${XDG_RUNTIME_DIR:-/tmp}
notes="$run/claude-compact-$sid.md"
warned="$run/claude-ctx-$sid.warned"
held="$run/claude-compact-$sid.held"

if [ -n "$sid" ] && [ "$trigger" = auto ] && [ -e "$warned" ] && [ ! -s "$notes" ]; then
  n=$(cat "$held" 2>/dev/null || echo 0)
  case $n in '' | *[!0-9]*) n=0 ;; esac
  if [ "$n" -lt 3 ]; then
    echo $((n + 1)) >"$held"
    echo "Compaction put off ($((n + 1))/3): write the notes for the summary to $notes now, then stop at a safe point." >&2
    exit 2
  fi
fi

cat <<'TEXT'
Keep in the summary, exactly:
- every standing instruction and constraint the user gave, in their words
  (what must never be done, what needs asking first, how to report);
- the task, what is done, what is open, and the next step, in order;
- decisions and the reason for each; things tried that failed, and why;
- files changed (paths), commit hashes, commands that matter;
- what was verified and how, and what was not verified;
- all messages of the user, verbatim where short.
TEXT
if [ -n "$sid" ] && [ -s "$notes" ]; then
  printf '\nNotes of the model for this summary:\n'
  cat "$notes"
  rm -f "$notes"
fi
rm -f "$held" 2>/dev/null
exit 0
