#!/usr/bin/env bash
# Claude Code PostToolUse hook: when the context is nearly full, tell the
# model once to wrap up and to write down what the summary must keep, and
# tell the user with a desktop notification that stays.
#
# The model writes its instructions to a file; precompact.sh hands that file
# to the compaction, so nothing has to be copied by hand.  Typing
#   /compact
# at the next stop is still the safest moment; automatic compaction uses
# the same file when it comes first.
set -u
input=$(cat)
[ -n "$(jq -r '.agent_id // empty' <<<"$input" 2>/dev/null)" ] && exit 0 # subagents have their own context
sid=$(jq -r '.session_id // empty' <<<"$input" 2>/dev/null)
[ -n "$sid" ] || exit 0
run=${XDG_RUNTIME_DIR:-/tmp}
left=$(cut -d. -f1 "$run/claude-ctx-$sid" 2>/dev/null)
case $left in '' | *[!0-9]*) exit 0 ;; esac
limit=${CLAUDE_CONTEXT_WARN_PERCENT:-15}
if [ "$left" -gt "$limit" ]; then
  rm -f "$run/claude-ctx-$sid.warned" # after a compaction: armed again
  exit 0
fi
[ -e "$run/claude-ctx-$sid.warned" ] && exit 0
: >"$run/claude-ctx-$sid.warned"
notes="$run/claude-compact-$sid.md"

# Lines of at most 41 characters and a title of at most 30: swaync shows
# those whole (measured on the thinkpad, see the dotfiles memory).
if command -v notify-send >/dev/null 2>&1 && [ -n "${WAYLAND_DISPLAY:-}${DISPLAY:-}" ]; then
  cwd=$(jq -r '.cwd // empty' <<<"$input" 2>/dev/null)
  notify-send -t 0 -a "Claude Code" "Claude: ${left}% context left" \
    "Session in $(basename "${cwd:-?}").
The model was told to reach a stopping
point and to write its notes for the
summary. When it stops, type:
  /compact
The notes are passed on by a hook; no
copying needed. Automatic compaction
uses them too." >/dev/null 2>&1 || true
fi

jq -n --arg left "$left" --arg notes "$notes" '{hookSpecificOutput: {hookEventName: "PostToolUse",
  additionalContext: ("About \($left)% of the context is left before automatic compaction. Do this now, in this order: (1) bring the current step to a safe stopping point (no half-applied edit, tests in a known state); (2) commit finished work if the user wants commits, update task notes and memory files that are due; (3) write to the file \($notes) what the summary of this conversation must keep: the user'"'"'s standing instructions and constraints word for word, the task and its open steps in order, decisions and their reasons, files changed, commit hashes, what was verified and how, what was not, and the next step. A hook hands that file to the compaction, automatic or /compact. (4) Tell the user in one line that the notes are written and that /compact can be run now; then carry on with the work if steps remain.")}}'
