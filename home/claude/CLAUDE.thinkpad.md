
## thinkpad

- Rebuild and switch: `nrs` (`statix check && sudo nixos-rebuild switch
  --flake .#thinkpad`). `sudo` needs no password for exactly that command.
  Inside the command sandbox `sudo` does not work; this one command runs
  outside it.
  Run it without asking whenever a change needs it.
- Only the iPhone's hotspot is metered (`nmcli -t -f NAME connection show
  --active` names the network). On it, before anything that downloads (a
  switch with new packages, `doom sync`): run the dry run, state the size,
  and ask. The dry run understates; say so. On any other network the size
  does not matter.
- Desktop: Hyprland with the Lua configuration. `hyprctl dispatch` takes
  `hl.dsp.*` calls there; scripts use `hypr-dispatch`, Emacs uses
  `+hyprland--dispatch`.

### Emacs

- Doom Emacs runs as a daemon the user works in all day. Never send it a
  signal, never run long or blocking code in it. Heavy work goes to a batch
  Emacs.
- Its Lisp lives in `~/dotfiles/home/doom/lisp` (linked, no switch needed).
  After every change: load the changed files into the running daemon (through
  the Emacs MCP server, from the checkout path), so the user can try it at
  once, and send a notification that says what to try.
- A `map!` with a described prefix wipes keys bound earlier under it: after
  loading such a file, load the files that bind under the same prefix later.
- Check like a user would: real key presses and a look at the result. The
  headless lab (`home/doom/lisp/familiar/test/lab/lab.sh`: its own display,
  keys, mouse, screenshots) is safe while the user works. In the user's own
  Emacs only when they have said the machine is free.
- Tests: `home/doom/test/run.sh` (byte-compile lint and ERT). For
  `lisp/familiar` also `make melpa` there before a push.
- Files the user may have open (the vault's Org files) are changed through
  Emacs (`edit_file`, `eval_elisp`), never written on disk behind the buffer.
  Tasks are found with org-ql, closed in place with a dated note.
