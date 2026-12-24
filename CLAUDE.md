# dotfiles

One flake for two NixOS machines: `thinkpad` (laptop) and `inari` (server).
Public repository: no secrets, addresses or personal data in any file.
General rules for both machines are in `~/.claude/CLAUDE.md` (source:
`home/claude/`); this file is only about the repository.

## Layout

- `flake.nix`: inputs, the two `nixosConfigurations`, checks. The home
  modules listed under `sharedModules` are given to **every** user of the
  thinkpad; a module meant for one user guards itself
  (`lib.mkIf (config.home.username == "wap")`, see `home/firefox.nix`).
- `hosts/<name>/`: what is particular to a machine.
- `modules/`: NixOS modules (system, services, users, web).
- `home/`: home-manager modules and the files they deploy. `home/common.nix`
  is for every user on both machines.
- `home/doom/`: Doom Emacs. `config.el`, `init.el`, `packages.el` are
  deployed by a switch; `lisp/` is linked to the checkout and needs none.
  `test/run.sh` lints and tests it. `lisp/familiar/` is a package of its own
  with its own `Makefile` (`make melpa` before a push).
- `home/hyprland/`: `hyprland.lua` is the configuration that runs;
  `hyprland.conf` is the older hyprlang one. `scripts/hypr-dispatch.sh`
  speaks both.
- `home/claude/`: Claude Code's global instructions and hooks.

## Commands

- thinkpad: `nrs` = `statix check && sudo nixos-rebuild switch --flake
  .#thinkpad`. Check the download first on a metered line:
  `nix build .#nixosConfigurations.thinkpad.config.system.build.toplevel
  --dry-run`.
- inari is switched from the thinkpad (`nrsi`), never rebooted by an agent.
- `make emacs-check` or `home/doom/test/run.sh`: Emacs lint and tests.
- `make ci`: what CI checks (flake checks with formatting, the Emacs suite,
  familiar's MELPA checks), about a minute and a half, no download. The
  pre-push hook (`.githooks/pre-push`, enabled with `git config
  core.hooksPath .githooks`) runs it; do not push with `--no-verify`. New
  Nix files are formatted with `alejandra` first.
- CI (`.github/workflows/ci.yml`) runs the same and builds the hosts; look
  at it after a push (`gh run list`).

## Conventions

- New files are `git add`ed before a build: the flake sees tracked files only.
- One step per commit, built and switched before the next. Commit messages:
  `type(scope): what changed`, then why.
- A file that existed before home-manager managed it needs `force = true`
  (or it is moved aside as `*.bak`).
- Nix is formatted and linted (`statix check`); shell scripts pass
  `shellcheck`.
- Comments and documentation say what a thing does and why, in plain words.
