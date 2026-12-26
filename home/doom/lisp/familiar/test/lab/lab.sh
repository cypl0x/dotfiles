#!/bin/sh
# lab.sh: a throwaway Emacs in a real frame nobody else sees.
#
# A headless Wayland compositor (cage) with its own display runs a second
# Emacs daemon (your whole configuration, state in a temporary directory)
# and one frame.  Keys (wtype), the pointer (vptr) and screenshots (grim) go
# to that display only: nothing here can reach your session.  See README.org.
#
#   lab.sh start | stop
#   lab.sh key ARGS…        as wtype: 'text', -k Return, -M alt x -m alt
#   lab.sh click X Y [BUTTON] | move X Y | scroll X Y STEPS
#     (VPTR_HOLD=5 keeps the mouse there for 5 s: a native menu needs one)
#   lab.sh drag X Y X2 Y2   the left button held from one place to the other,
#     in a second (VPTR_DRAG_MS=60: as fast as a hand trembles in a click)
#   lab.sh shot NAME        a PNG in $LAB/shots/
#   lab.sh e 'LISP'         evaluate in the lab's Emacs
set -eu

LAB=${LAB:-${TMPDIR:-/tmp}/familiar-lab}
SERVER=${LAB_SERVER:-familiar-lab}
SIZE_W=1280 SIZE_H=720
here=$(cd "$(dirname "$0")" && pwd)
E="emacsclient -s $SERVER"
# The virtual pointer: one that is given (the flake's emacs-lab names its
# own), else one compiled into the lab's directory on the first start.
VPTR=${LAB_VPTR:-$LAB/vptr}

find_tool() { # on PATH, else one in the Nix store
  command -v "$1" 2>/dev/null && return
  for found in /nix/store/*-"$1"-[0-9]*/bin/"$1"; do
    [ -x "$found" ] && {
      echo "$found"
      return
    }
  done
}
dpy() { cat "$LAB/display"; }

case "${1:-}" in
start)
  mkdir -p "$LAB/state" "$LAB/shots"
  cage=$(find_tool cage)
  [ -n "$cage" ] || {
    echo "lab: cage not found" >&2
    exit 1
  }
  [ -x "$VPTR" ] || "$here/build-vptr.sh" "$LAB"
  if [ -n "${LAB_EMACS:-}" ]; then
    # Another Emacs (neomacs): no daemon, one frame, its server under SERVER.
    start="exec $LAB_EMACS --eval '(progn (setq server-name \"$SERVER\") (server-start))' >\"$LAB/daemon.log\" 2>&1"
  else
    start="emacs --daemon=$SERVER >\"$LAB/daemon.log\" 2>&1
exec emacsclient -s $SERVER -c"
  fi
  cat >"$LAB/inside.sh" <<EOF
#!/bin/sh
echo "\$WAYLAND_DISPLAY" > "$LAB/display"
$start
EOF
  chmod +x "$LAB/inside.sh"
  rm -f "${XDG_RUNTIME_DIR:-/run/user/$(id -u)}/emacs/$SERVER"
  (env -u DISPLAY WLR_BACKENDS=headless WLR_LIBINPUT_NO_DEVICES=1 WLR_RENDERER=pixman \
    setsid "$cage" -- "$LAB/inside.sh" >"$LAB/cage.log" 2>&1 &)
  frames=2 # the daemon's own and the client's; a plain Emacs (LAB_EMACS) has one
  [ -z "${LAB_EMACS:-}" ] || frames=1
  i=0
  until $E -e '(length (frame-list))' 2>/dev/null | grep -q "$frames"; do
    i=$((i + 1))
    [ $i -lt 120 ] || {
      echo "lab: Emacs did not start" >&2
      exit 1
    }
    command sleep 0.5
  done
  # Nothing of yours is written: no exit hooks, state in $LAB/state.
  $E -e "(progn
       (setq kill-emacs-hook nil kill-emacs-query-functions nil confirm-kill-emacs nil
             familiar-ask-directory \"$LAB/state/ask/\"
             familiar-history-directory \"$LAB/state/history/\"
             familiar-ledger-file \"$LAB/state/ledger.eld\"
             familiar-ask-modifiers nil
             savehist-file \"$LAB/state/savehist\"
             recentf-save-file \"$LAB/state/recentf\")
       (when (boundp 'persp-auto-save-opt) (setq persp-auto-save-opt 0))
       ;; A configuration's own recorders of slow commands and freezes: the
       ;; lab's are not yours, and a freeze here must not be announced on
       ;; your desktop.
       (when (boundp '+datapass-traffic-file)
         (setq +datapass-traffic-file \"$LAB/state/datapass-traffic.eld\"
               +datapass-history-file \"$LAB/state/datapass-history.eld\"))
       (when (boundp '+perf-slow-file)
         (setq +perf-slow-file \"$LAB/state/slow-commands.eld\"
               +perf-freeze-dir \"$LAB/state/freezes/\"
               +perf-freeze-threshold most-positive-fixnum
               +perf-analytics-dismissed-file \"$LAB/state/perf-suggestions.eld\"))
       (setq +prose-index-file \"$LAB/state/prose-index.eld\"
             +prose-analytics-history-file \"$LAB/state/prose-history.eld\"
             +prose-analytics-dismissed-file \"$LAB/state/prose-suggestions.eld\"
             +session-analytics-dismissed-file \"$LAB/state/session-suggestions.eld\"
             +session-tips-file \"$LAB/state/session-tips.eld\"
             +prompt-sessions-file \"$LAB/state/prompt-sessions.eld\"
             +prompt-sessions-dismissed-file \"$LAB/state/prompt-suggestions.eld\"
             +prose-tips-file \"$LAB/state/prose-tips.eld\")
       (savehist-mode -1) (recentf-mode -1)
       ;; No ghost-text suggestions: each would be a paid request to the API.
       (remove-hook 'prog-mode-hook 'minuet-auto-suggestion-mode)
       (remove-hook 'org-mode-hook '+suggest-prose-h)
       (remove-hook 'markdown-mode-hook '+suggest-prose-h)
       (dolist (b (buffer-list))
         (with-current-buffer b
           (when (bound-and-true-p minuet-auto-suggestion-mode) (minuet-auto-suggestion-mode -1))))
       (frame-parameter (car (frame-list)) 'display))"
  # The first key of a new virtual keyboard can be lost: spend one.
  WAYLAND_DISPLAY=$(dpy) wtype -k Escape
  ;;
stop)
  $E -e '(let (kill-emacs-hook kill-emacs-query-functions confirm-kill-emacs) (kill-emacs))' \
    2>/dev/null || true
  ;;
key)
  shift
  WAYLAND_DISPLAY=$(dpy) wtype "$@"
  ;;
click) WAYLAND_DISPLAY=$(dpy) "$VPTR" $SIZE_W $SIZE_H click "$2" "$3" "${4:-1}" ;;
move) WAYLAND_DISPLAY=$(dpy) "$VPTR" $SIZE_W $SIZE_H move "$2" "$3" ;;
scroll) WAYLAND_DISPLAY=$(dpy) "$VPTR" $SIZE_W $SIZE_H scroll "$2" "$3" "$4" ;;
drag) WAYLAND_DISPLAY=$(dpy) "$VPTR" $SIZE_W $SIZE_H drag "$2" "$3" "$4" "$5" ;;
shot)
  WAYLAND_DISPLAY=$(dpy) grim "$LAB/shots/$2.png"
  echo "$LAB/shots/$2.png"
  ;;
e)
  shift
  $E -e "$@"
  ;;
*)
  sed -n '2,13p' "$0"
  exit 2
  ;;
esac
