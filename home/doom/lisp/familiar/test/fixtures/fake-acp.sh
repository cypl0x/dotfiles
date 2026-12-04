#!/usr/bin/env bash
# A stand-in for an ACP agent (JSON-RPC, one message a line, over stdio) in
# familiar's tests.  FAKE_ACP_LOG, if set, is a file every line read is
# appended to.  FAKE_ACP_MODE:
#   (unset)       a prompt is answered: a thought, "po", a tool call and its
#                 result, "ng", usage; stop reason end_turn
#   hang          "po", then nothing until session/cancel: stop reason cancelled
#   die           "po", a line on stderr, exit 3
#   permission    asks to run a tool before answering; says what it was told
#   refuse-model  session/set_config_option fails
set -u
export LC_ALL=C
mode=${FAKE_ACP_MODE:-}
hanging=
asking=
id_of() { grep -o '"id":[0-9]*' <<<"$1" | head -n 1 | cut -d: -f2; }
say() { printf '%s\n' "$1"; }
update() { say "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"acp-session-1\",\"update\":$1}}"; }
chunk() { update "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"$1\"}}"; }
while IFS= read -r line; do
  if [ -n "${FAKE_ACP_LOG:-}" ]; then printf '%s\n' "$line" >> "$FAKE_ACP_LOG"; fi
  id=$(id_of "$line")
  case "$line" in
    *'"method":"initialize"'*)
      if [ -n "${FAKE_ACP_HTTP:-}" ]; then caps='{"mcpCapabilities":{"http":true}}'; else caps='{}'; fi
      say "{\"jsonrpc\":\"2.0\",\"id\":$id,\"result\":{\"protocolVersion\":1,\"agentCapabilities\":$caps}}" ;;
    *'"method":"session/new"'*)
      say "{\"jsonrpc\":\"2.0\",\"id\":$id,\"result\":{\"sessionId\":\"acp-session-1\"}}" ;;
    *'"method":"session/resume"'*)
      say "{\"jsonrpc\":\"2.0\",\"id\":$id,\"result\":{}}" ;;
    *'"method":"session/set_config_option"'*)
      if [ "$mode" = refuse-model ]; then
        say "{\"jsonrpc\":\"2.0\",\"id\":$id,\"error\":{\"code\":-32602,\"message\":\"No such option\"}}"
      else
        say "{\"jsonrpc\":\"2.0\",\"id\":$id,\"result\":{}}"
      fi ;;
    *'"method":"session/cancel"'*)
      if [ -n "$hanging" ]; then
        say "{\"jsonrpc\":\"2.0\",\"id\":$hanging,\"result\":{\"stopReason\":\"cancelled\"}}"
        hanging=
      fi ;;
    *'"method":"session/prompt"'*)
      case "$mode" in
        hang) chunk "po"; hanging=$id ;;
        die) chunk "po"; echo "boom: out of cheese" >&2; exit 3 ;;
        permission)
          asking=$id
          say '{"jsonrpc":"2.0","id":900,"method":"session/request_permission","params":{"sessionId":"acp-session-1","toolCall":{"toolCallId":"t1","title":"delete_everything"},"options":[{"optionId":"yes","name":"Allow","kind":"allow_once"},{"optionId":"no","name":"Reject","kind":"reject_once"}]}}' ;;
        *)
          update '{"sessionUpdate":"agent_thought_chunk","content":{"type":"text","text":"thinking"}}'
          chunk "po"
          update '{"sessionUpdate":"tool_call","toolCallId":"t1","title":"look","kind":"read","status":"pending","rawInput":{"at":"point"}}'
          update '{"sessionUpdate":"tool_call_update","toolCallId":"t1","status":"completed","content":[{"type":"content","content":{"type":"text","text":"seen"}}]}'
          chunk "ng"
          update '{"sessionUpdate":"usage_update","used":1200,"size":200000,"cost":{"amount":0.0123,"currency":"USD"}}'
          say "{\"jsonrpc\":\"2.0\",\"id\":$id,\"result\":{\"stopReason\":\"end_turn\",\"usage\":{\"inputTokens\":10,\"outputTokens\":2,\"cachedReadTokens\":5}}}" ;;
      esac ;;
    *'"id":900'*)
      case "$line" in
        *'"optionId":"yes"'*) chunk "allowed" ;;
        *'"optionId":"no"'*) chunk "refused" ;;
        *) chunk "unanswered" ;;
      esac
      say "{\"jsonrpc\":\"2.0\",\"id\":$asking,\"result\":{\"stopReason\":\"end_turn\"}}" ;;
  esac
done
