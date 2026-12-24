#!/usr/bin/env bash
# Claude Code PostToolUse hook for the tools that write files themselves
# (Edit, Write, MultiEdit, NotebookEdit): tell the running Emacs which file
# this session just wrote and what it added, so that text is marked there as
# the agent's (familiar-trace.el: a bar in the fringe, who and when at the
# cursor's line).  What goes through the Emacs MCP server is marked without
# this; these tools write the disk behind Emacs.
#
# Emacs gets a small JSON file (the session, the file, the tool's own diff),
# not the text of the file, and deletes it.  Without an Emacs server (inari,
# Emacs not running) nothing happens.
set -u
run=${XDG_RUNTIME_DIR:-/run/user/$(id -u)}
[ -S "$run/emacs/server" ] || exit 0
command -v emacsclient >/dev/null 2>&1 || exit 0
tmp=$(mktemp "$run/claude-trace-XXXXXX") || exit 0
trap 'rm -f "$tmp"' EXIT
jq -c 'select((.tool_response | type) == "object")
       | {session_id, cwd, tool_name,
          tool_input: {file_path: .tool_input.file_path},
          tool_response: {filePath: .tool_response.filePath,
                          type: .tool_response.type,
                          structuredPatch: .tool_response.structuredPatch}}' \
  >"$tmp" 2>/dev/null || exit 0
[ -s "$tmp" ] || exit 0
timeout 2 emacsclient -e \
  "(and (fboundp 'familiar-trace-claude-hook) (familiar-trace-claude-hook \"$tmp\"))" \
  >/dev/null 2>&1
exit 0
