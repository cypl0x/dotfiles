# This machine and how to work on it

Deployed from the dotfiles repository (`home/claude/`, linked to
`~/.claude/CLAUDE.md` by home-manager). Change it there, not here. The
repository is public: no addresses, names, mail addresses or secrets in it.

## The systems

- Two NixOS machines, both configured by one flake in `~/dotfiles`:
  **thinkpad** (laptop: Hyprland, Doom Emacs, the daily machine) and
  **inari** (a rented server, reached by SSH).
- Configuration is changed in the repository and then switched. A file under
  `~/.config` that is a link into `/nix/store` is managed: edit its source in
  `~/dotfiles`, never the link's target and never a copy beside it.
- Notes and tasks live in `~/vault` (Org files). New tasks and their state
  are in `~/vault/inbox.org` only.

## Rules that hold everywhere

- Edit source files by exact text (the Edit tool), never with `sed -i` or
  `perl -pi`: a pattern that matches nothing fails silently.
- Never `git stash`. To compare with HEAD use `git show` or a worktree.
- Never print files that hold credentials or tokens, not even shortened.
  Name the keys, not the values.
- Small commits, one step each, and check after each (build, tests) before
  the next. Stage new files before a Nix build: the flake sees only what git
  knows.
- Before a bug is reported anywhere: an isolated reproduction first, then a
  search of issues, pull requests and commits.
- `~/dotfiles` has an agent of its own that works there all the time. Unless
  you are that agent or the user started you in `~/dotfiles`, do not edit or
  commit there: queue a message to that agent through agent-shell (what, why,
  how to check) and let it make the change. Where it cannot be reached (from
  inari), file a task in the inbox instead. Reading is fine.
- Read the clock (`date`) before writing any time into a note or a message.
  Timestamps in task notes carry the time: `[2026-12-24 Do 10:09]`.
- Report what was checked and how, and what was not. A test that was not run
  is said to be not run.
- Nothing about the user or their projects goes to outside services unless
  they ask for it.

## Context and compaction

A hook watches how much context is left. When it says so (about 15 % left):
bring the step to a safe stopping point, commit what is finished if commits
are wanted, bring task notes and memory up to date, and write to the file the
hook names what the summary must keep (the user's standing instructions word
for word, open steps in order, decisions with reasons, files, commit hashes,
what was verified). Then say in one line that `/compact` can be run. The
file is handed to the compaction by a second hook, typed or automatic.

## Notifications

The user is told about important things by a desktop notification that
stays: `notify-send -t 0 -a Claude "TITLE" "BODY"`. Say what happened and
what can be tried now. Title at most 30 characters, each line of the body at
most 41; longer ones are cut or wrapped badly by the notification daemon. On
inari there is no display: the hooks there do nothing visible, write to the
task note instead.
