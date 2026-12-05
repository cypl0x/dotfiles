#!/usr/bin/env bash
# demo.sh: a two-minute walk through the agent backend in YOUR running
# Emacs, typed with real keys (wtype) into a frame of its own, for you to
# watch.  Not the lab: this one uses your daemon, your subscription and your
# conversations' directory.  Hyprland only (hyprctl), needs wtype, jq, grim.
#
# It opens a frame titled claude-demo and waits until that frame has the
# focus (move the pointer onto it); every key is sent only while it still
# has it, and the walk stops the moment it hasn't.  Your *familiar-ask*
# conversation is replaced by a new one (the old one: SPC o l h).
set -u
dir=${TMPDIR:-/tmp}/familiar-demo
mkdir -p "$dir"
printf '* Shopping\n- apples\n- pears\n- plums\n\n* Code\n#+begin_src emacs-lisp\n(defun add (a b) (+ a b))\n#+end_src\n' >"$dir/notes.org"

E() { timeout 20 emacsclient -e "$1"; }
title() { hyprctl activewindow -j | jq -r '.title'; }
note() {
  notify-send -t 5000 "familiar demo" "$1"
  E "(message \"familiar demo: %s\" \"$1\")" >/dev/null
}
bye() {                         # MESSAGE [STATUS]: clean up, say why, leave
  E '(progn (when (bound-and-true-p transient--prefix) (transient--emergency-exit))
            (when (and (boundp (quote familiar-demo-frame)) (frame-live-p familiar-demo-frame))
              (delete-frame familiar-demo-frame))
            (let ((b (find-buffer-visiting "'"$dir"'/notes.org")))
              (when (and b (not (buffer-modified-p b))) (kill-buffer b)))
            t)' >/dev/null
  notify-send -t 15000 "familiar demo ended" "$1"
  exit "${2:-0}"
}
guard() { [ "$(title)" = "claude-demo" ] || bye "Stopped: the demo frame lost the focus ($1). Nothing was typed elsewhere." 1; }
key() { guard "before a key"; wtype "$@"; sleep 0.4; }
say() { guard "before text"; wtype -d 25 "$1"; sleep 0.4; }
prompt_open() { [ "$(E '(and (active-minibuffer-window) t)')" = t ] || bye "Stopped: the M-ß prompt did not open." 1; }
in_notes() {                    # the demo frame's selected window shows the notes
  [ "$(E '(equal (buffer-file-name (window-buffer (frame-selected-window familiar-demo-frame))) "'"$dir"'/notes.org")')" = t ] ||
    bye "Stopped: another window than the notes is selected." 1
}
answered() {                    # wait for the agent, 90 s at most
  for _ in $(seq 1 30); do
    sleep 3
    [ "$(E '(let ((b (get-buffer "*familiar-ask*"))) (and b (buffer-local-value (quote familiar-ask--agent-turn) b) t))')" = nil ] && return 0
  done
  return 1
}

[ "$(E '(and (active-minibuffer-window) t)')" = nil ] || { echo "demo: a minibuffer is open in Emacs" >&2; exit 1; }
E '(progn (setq familiar-demo-frame (make-frame (quote ((title . "claude-demo") (name . "claude-demo")))))
          (with-selected-frame familiar-demo-frame (find-file "'"$dir"'/notes.org") (goto-char (point-min)))
          t)' >/dev/null
notify-send -t 20000 "familiar demo: move the pointer onto the frame claude-demo" \
  "That starts it (within two minutes); taking the focus away stops it."
for _ in $(seq 1 120); do [ "$(title)" = "claude-demo" ] && break; sleep 1; done
[ "$(title)" = "claude-demo" ] || bye "Not run: the demo frame never had the focus. Nothing was typed." 2
sleep 2
key -k Escape

note "1/5  SPC o l: the keys; then z: the menu"
key -k space; key o; key l; sleep 4
key z; sleep 5
grim "$dir/1-menu.png"
key -M ctrl g -m ctrl; sleep 1
[ "$(E '(and (bound-and-true-p transient--prefix) t)')" = nil ] || E '(transient--emergency-exit)' >/dev/null

note "2/5  M-ß … @agent: Claude Code answers, on the subscription"
key -M alt 'ß' -m alt; sleep 1; prompt_open
key -M ctrl u -m ctrl
say 'Which fruits are on my list? One line. @agent @fast @new'; sleep 2
key -k Return
answered || bye "Stopped: no answer within 90 s." 1
sleep 4; grim "$dir/2-answer.png"

note "3/5  A long answer, the conversation closed meanwhile: watch the mode line"
in_notes
key -M alt 'ß' -m alt; sleep 1; prompt_open
key -M ctrl u -m ctrl
say 'Write 300 words about plums. @agent @fast @follow-up'; key -k Return; sleep 4
in_notes
key -k space; key '~'; sleep 2
answered || bye "Stopped: no answer within 90 s." 1
sleep 3; grim "$dir/3-answered-out-of-sight.png"

note "4/5  SPC o l j: to the answer that waits"
key -k space; key o; key l; key j; sleep 5
grim "$dir/4-jumped.png"

note "5/5  SPC o l h: earlier conversations of both backends"
key -k space; key o; key l; key h; sleep 6
grim "$dir/5-picker.png"
key -M ctrl g -m ctrl; sleep 1
[ "$(E '(and (active-minibuffer-window) t)')" = nil ] || { key -M ctrl g -m ctrl; sleep 1; }
bye "Done. Screenshots in $dir."
