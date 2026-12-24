#!/usr/bin/env bash
# Claude Code status line: remembers how much context the session has left
# (hooks are not told; context-watch.sh reads it from here) and shows it.
input=$(cat)
sid=$(jq -r '.session_id // empty' <<<"$input" 2>/dev/null)
left=$(jq -r '.context_window.remaining_percentage // empty' <<<"$input" 2>/dev/null)
[ -n "$sid" ] && printf '%s\n' "$left" >"${XDG_RUNTIME_DIR:-/tmp}/claude-ctx-$sid"
[ -n "$left" ] && printf 'context left: %s%%' "${left%.*}"
exit 0
