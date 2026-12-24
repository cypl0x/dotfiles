#!/usr/bin/env bash
# Claude Code status line: remembers how much context the session has left
# (hooks are not told; context-watch.sh reads it from here), then shows the
# caveman badge as before, if that plugin is installed.
input=$(cat)
sid=$(jq -r '.session_id // empty' <<<"$input" 2>/dev/null)
if [ -n "$sid" ]; then
  jq -r '.context_window.remaining_percentage // empty' <<<"$input" 2>/dev/null \
    >"${XDG_RUNTIME_DIR:-/tmp}/claude-ctx-$sid"
fi
# The plugin's directory carries its version; the newest one is taken.
# shellcheck disable=SC2012
badge=$(ls -t "$HOME"/.claude/plugins/cache/caveman/caveman/*/hooks/caveman-statusline.sh 2>/dev/null | head -n1)
[ -n "$badge" ] && exec bash "$badge" <<<"$input"
exit 0
