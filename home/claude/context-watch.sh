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
transcript=$(jq -r '.transcript_path // empty' <<<"$input" 2>/dev/null)
if [ -z "$left" ]; then
  # No status line (a session run through the SDK, as from Emacs): take
  # what the last answer used from the transcript, against the window at
  # which Claude Code compacts (400k unless changed with /autocompact).
  window=${CLAUDE_AUTOCOMPACT_WINDOW:-400000}
  if [ -r "$transcript" ]; then
    used=$(tail -n 200 "$transcript" 2>/dev/null |
      jq -rs '[.[] | select(.type == "assistant" and (.isSidechain | not)) | .message.usage // empty
               | (.input_tokens // 0) + (.cache_read_input_tokens // 0) + (.cache_creation_input_tokens // 0)]
              | last // empty' 2>/dev/null)
    case $used in '' | *[!0-9]*) ;; *) left=$((100 - used * 100 / window)) && [ "$left" -lt 0 ] && left=0 ;; esac
  fi
fi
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
#
# Which session?  With several running, "Session in doom." (the directory
# it happened to be in) did not say.  A session of agent-shell is announced
# by Emacs, under the name its buffer has, and a click goes to it
# (+agent-notify.el).  Any other session is named here: the project it began
# in and the title Claude Code gave it.
if command -v notify-send >/dev/null 2>&1 && [ -n "${WAYLAND_DISPLAY:-}${DISPLAY:-}" ]; then
  shown=
  case $sid in
  *[!0-9a-fA-F-]*) ;; # not an id to put into Lisp
  *)
    if command -v emacsclient >/dev/null 2>&1; then
      shown=$(timeout 2 emacsclient -e \
        "(and (fboundp '+agent-notify-context) (+agent-notify-context \"$sid\" $left))" 2>/dev/null)
    fi
    ;;
  esac
  if [ "$shown" != t ]; then
    cwd=$(jq -r '.cwd // empty' <<<"$input" 2>/dev/null)
    began='' title=''
    if [ -r "$transcript" ]; then
      began=$(head -n 40 "$transcript" 2>/dev/null | jq -r 'select(.cwd != null) | .cwd' 2>/dev/null | head -n 1)
      title=$(tail -n 400 "$transcript" 2>/dev/null |
        jq -r 'select(.type == "custom-title" or .type == "ai-title") | .customTitle // .aiTitle // empty' 2>/dev/null |
        tail -n 1)
    fi
    began=${began:-$cwd}
    name=$(basename "${began:-?}")${title:+: $title}
    notify-send -t 0 -a "Claude Code" "Claude: ${left}% context left" \
      "$(printf '%s\n' "$name" | fold -s -w 41 | while IFS= read -r line; do printf '%s\n' "${line%"${line##*[! ]}"}"; done)
It was told to reach a stopping point
and to write its notes for the summary.
When it stops, type /compact there." >/dev/null 2>&1 || true
  fi
fi

jq -n --arg left "$left" --arg notes "$notes" '{hookSpecificOutput: {hookEventName: "PostToolUse",
  additionalContext: ("About \($left)% of the context is left before automatic compaction. Do this now, in this order: (1) bring the current step to a safe stopping point (no half-applied edit, tests in a known state); (2) commit finished work if the user wants commits, update task notes and memory files that are due; (3) write to the file \($notes) what the summary of this conversation must keep: the user'"'"'s standing instructions and constraints word for word, the task and its open steps in order, decisions and their reasons, files changed, commit hashes, what was verified and how, what was not, and the next step. A hook hands that file to the compaction, automatic or /compact. (4) Tell the user in one line that the notes are written and that /compact can be run now; then carry on with the work if steps remain.")}}'
