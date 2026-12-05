#!/usr/bin/env bash
# A stand-in for `claude -p --input-format stream-json --output-format
# stream-json` in familiar's tests: for each prompt line on stdin it writes
# the recorded stream FAKE_CLAUDE_STREAM.  FAKE_CLAUDE_MODE:
#   (unset)   the stream, whole lines
#   chunked   the stream in 7-byte pieces (lines cut anywhere, UTF-8 too)
#   die       half the stream, a line on stderr, exit 3
#   hang      half the stream, then wait; an interrupt request ends the turn
# FAKE_CLAUDE_ARGS, if set, is a file the arguments are written to (one a line);
# FAKE_CLAUDE_STDIN one every line read is appended to.
set -u
export LC_ALL=C
if [ -n "${FAKE_CLAUDE_ARGS:-}" ]; then printf '%s\n' "$@" >"$FAKE_CLAUDE_ARGS"; fi
stream=${FAKE_CLAUDE_STREAM:?}
mode=${FAKE_CLAUDE_MODE:-}
half=$((($(wc -l <"$stream") + 1) / 2))
hanging=
while IFS= read -r line; do
  if [ -n "${FAKE_CLAUDE_STDIN:-}" ]; then printf '%s\n' "$line" >>"$FAKE_CLAUDE_STDIN"; fi
  case "$line" in
  *'"interrupt"'*)
    if [ -n "$hanging" ]; then
      printf '%s\n' '{"type":"result","subtype":"error_during_execution","is_error":true,"result":"","usage":{"input_tokens":1,"output_tokens":1},"total_cost_usd":0}'
      hanging=
    fi
    ;;
  *'"type":"user"'*)
    case "$mode" in
    chunked) while IFS= read -r -N 7 piece || [ -n "$piece" ]; do printf '%s' "$piece"; done <"$stream" ;;
    die)
      head -n "$half" "$stream"
      echo "boom: out of cheese" >&2
      exit 3
      ;;
    hang)
      head -n "$half" "$stream"
      hanging=1
      ;;
    *) cat "$stream" ;;
    esac
    ;;
  esac
done
