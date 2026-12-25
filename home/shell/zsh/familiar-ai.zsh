# familiar-ai.zsh — a shell command in plain words, answered by Emacs.
#
#   ß      at an empty prompt: type what you want, Enter asks.  Anywhere
#          else it types ß.
#   Alt+ß  anywhere, like M-ß in Emacs: what is on the prompt is the
#          question: type "nix files changed today", Alt+ß.
#
# The command comes onto the prompt and is never run by itself: Enter runs
# it, edit it first if you like; below it a line says what it does, and
# that it is risky if it is.  A question that wants no command is answered
# above the prompt.  Ctrl-C or Ctrl-G gives up.
#
# Emacs answers, over the OpenAI-like endpoint of familiar
# (familiar-openai.el): its fast model, its ledger and budget.  Until
# Atuin 18.28 this was Atuin's own AI box, which it has removed.
#
# The token is read when used and handed to curl through a pipe, not on its
# command line, which other users can read.

typeset -g FAMILIAR_AI_URL=http://127.0.0.1:39391
typeset -g FAMILIAR_AI_TOKEN_FILE=${XDG_STATE_HOME:-$HOME/.local/state}/emacs/familiar-mcp-http-token
typeset -g FAMILIAR_AI_SYSTEM='You turn what the user wants into one shell command. Reply with one JSON object and nothing else, no code fence: {"command": "…", "danger": "low|medium|high", "text": "…"}. command: for their shell and system, "" when the question wants no command. danger: low only reads; medium changes files or state and is easy to undo; high is destructive or hard to undo (rm -r, force pushes, dd, chmod -R). text: with a command, what it does in at most twelve words; without one, the answer in a few plain lines. Write text in the language of the question. Never pretend to have run anything.'

zmodload -F zsh/net/tcp b:ztcp 2>/dev/null

# Is Emacs serving?  A TCP connect to the port: instant either way.
_familiar_ai_up() {
    [[ -r $FAMILIAR_AI_TOKEN_FILE ]] || return 1
    (( $+commands[curl] && $+commands[jq] )) || return 1
    (( $+builtins[ztcp] )) || return 0          # can't tell: let curl try
    ztcp 127.0.0.1 ${FAMILIAR_AI_URL##*:} 2>/dev/null || return 1
    ztcp -c $REPLY
}

# The answer to the question $1: command, danger and text, a record
# separator between them.  On a failure its reason, and status 1.
_familiar_ai_request() {
    local body answer
    body=$(jq -n --arg system "$FAMILIAR_AI_SYSTEM" --arg question "$1" \
              --arg where "Shell: zsh $ZSH_VERSION. System: $OSTYPE. Directory: $PWD. The command before: ${history[$((HISTCMD - 1))]:-none}" \
              '{model: "fast", messages: [{role: "system", content: ($system + "\n\n" + $where)}, {role: "user", content: $question}]}') || return 1
    answer=$(print -r -- "$body" | curl -sS -m 90 -H @<(print -r -- "Authorization: Bearer $(<$FAMILIAR_AI_TOKEN_FILE)") \
                                        -H 'Content-Type: application/json' --data-binary @- \
                                        $FAMILIAR_AI_URL/v1/chat/completions 2>&1) || { print -r -- "$answer"; return 1; }
    # A model may put a fence around it all the same, or just answer.
    print -r -- "$answer" | jq -ej '
      if .error then (.error.message | halt_error(1)) else . end
      | .choices[0].message.content
      | gsub("^\\s*```[a-z]*\\s*|\\s*```\\s*$"; "")
      | . as $plain | (try fromjson catch null)
      | if type == "object" then . else {text: $plain} end
      | [.command // "", .danger // "low", .text // ""] | map(tostring) | join("\u001e")' 2>&1
}

# Ask $1 and put the command on the prompt; $2 is put back if there is none.
_familiar_ai_ask() {
    local answer
    if ! _familiar_ai_up; then
        BUFFER=$2 CURSOR=${#2}
        zle -M "ß: Emacs isn't serving AI (M-x familiar-mcp-http-start)"
        return 1
    fi
    BUFFER=$1 CURSOR=${#1}
    zle -R "✦ Emacs is thinking… (Ctrl-C gives up)"
    BUFFER=$2 CURSOR=${#2}                      # stands if this is broken off
    if ! answer=$(_familiar_ai_request "$1"); then
        zle -M "ß: ${answer:-stopped}"
        return 1
    fi
    local -a part=("${(@ps:\x1e:)answer}")
    if [[ -n $part[1] ]]; then
        BUFFER=$part[1] CURSOR=${#part[1]}
        local note=$part[3]
        [[ $part[2] == high ]] && note="⚠ risky: $note"
        zle -M "$note"
    elif [[ -n $part[3] ]]; then
        zle -I
        print -r -- "✦ $part[3]"
    else
        zle -M "ß: an empty answer"
    fi
}

# The question, typed on the prompt itself with a mark before it.
_familiar_ai_read() {
    local PREDISPLAY="✦ " _familiar_ai_reading=1
    BUFFER="" CURSOR=0
    zle recursive-edit
    local -i status_=$?
    REPLY=$BUFFER
    BUFFER="" CURSOR=0
    return $status_
}

# ß: only at an empty prompt.
self-familiar-ai-sz() {
    if [[ -z $BUFFER && -z $_familiar_ai_reading ]]; then
        local REPLY
        _familiar_ai_read && [[ -n ${REPLY//[[:space:]]/} ]] && _familiar_ai_ask "$REPLY" ""
        zle -K main 2>/dev/null
        return 0
    fi
    # Not `zle self-insert': from a widget on a multibyte key it inserted
    # nothing (pty test: "straße" came out "strae").
    LBUFFER+=ß
}

# Alt+ß: the current line is the question.
familiar-ai-meta-sz() {
    if [[ -n $_familiar_ai_reading ]]; then
        zle accept-line                          # in the question: ask it
    elif [[ -z ${BUFFER//[[:space:]]/} ]]; then
        zle self-familiar-ai-sz
    else
        _familiar_ai_ask "$BUFFER" "$BUFFER"
    fi
}

zle -N self-familiar-ai-sz
zle -N familiar-ai-meta-sz
bindkey 'ß' self-familiar-ai-sz
bindkey '\eß' familiar-ai-meta-sz
