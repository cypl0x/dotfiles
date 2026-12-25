{
  config,
  lib,
  pkgs,
  tallystick,
  ...
}:
# tallystick, agent usage at a glance (~/dev/tallystick), for wap: Claude Code's
# and Codex's limits and tokens. A user timer measures every five minutes and
# writes one record per agent to ~/.local/state/tallystick/usage; Waybar's
# custom/claude (home/hyprland/waybar/config.jsonc) prints the record with
# `tallystick waybar claude`, and a click on it toggles the panel.
#
# The agents on inari use the same account. Their transcripts are copied here
# by a second timer, so that the tokens they used are counted too and the
# analytics in Emacs can read them. The agents' memory, tool output, plans and
# prompt history come along: inari runs on one disk, and an agent resumed after
# its loss needs them. One way only: nothing is written to inari.
let
  isWap = config.home.username == "wap";
  remote = "cypl0x@wolfhard.net";
  mirror = "${config.xdg.dataHome}/transcripts/inari";
  # Transcripts only grow. --append-verify sends what was appended (the file
  # keeps its inode, so tallystick reads only that too) and leaves a copy alone
  # that is longer than the original. The other files are replaced whole. With
  # that, no --delete and no empty files, a broken or emptied inari cannot empty
  # the copy. The login (.credentials.json) stays where it is. The key is read
  # from its file, not from an agent the unit cannot see; a host that cannot be
  # reached is tried again next time.
  sync = pkgs.writeShellApplication {
    name = "transcripts-sync-inari";
    runtimeInputs = [pkgs.rsync pkgs.openssh];
    text = ''
      mkdir -p "${mirror}/claude/projects" "${mirror}/codex/sessions" "${mirror}/claude-home"
      failed=0
      copy() { # FROM TO OPTIONS…; one that fails does not stop the others
        local from=$1 to=$2
        shift 2
        rsync --archive --compress --compress-choice=zstd --min-size=1 \
          --prune-empty-dirs --exclude='.credentials.json' "$@" \
          --rsh='ssh -o BatchMode=yes -o IdentityAgent=none -o ConnectTimeout=20' \
          "${remote}:$from" "$to" || failed=1
      }
      copy .claude/projects/ "${mirror}/claude/projects/" \
        --append-verify --include='*/' --include='*.jsonl' --exclude='*'
      copy .codex/sessions/ "${mirror}/codex/sessions/" \
        --append-verify --include='*/' --include='*.jsonl' --exclude='*'
      copy .claude/projects/ "${mirror}/claude/projects/" --exclude='*.jsonl'
      # file-history (half a gigabyte, for undoing edits in a session) is left out.
      copy .claude/ "${mirror}/claude-home/" --include='/history.jsonl' \
        --include='/plans/***' --include='/tasks/***' --include='/paste-cache/***' --exclude='*'
      exit "$failed"
    '';
  };
in {
  imports = [tallystick.homeManagerModules.default];

  config = lib.mkIf isWap {
    programs.tallystick = {
      enable = true;
      collect = {
        claudeDirs = ["${mirror}/claude/projects"];
        codexDirs = ["${mirror}/codex/sessions"];
      };
    };

    systemd.user.services.transcripts-sync-inari = {
      Unit.Description = "Copy the agents' transcripts and memory from inari";
      Service = {
        Type = "oneshot";
        ExecStart = lib.getExe sync;
        Nice = 10;
        TimeoutStartSec = 900;
      };
    };

    # Hourly: the line is metered, and an hour of transcripts is a few
    # megabytes compressed. `systemctl --user start transcripts-sync-inari`
    # copies now.
    systemd.user.timers.transcripts-sync-inari = {
      Unit.Description = "Copy the agents' transcripts from inari, hourly";
      Timer = {
        OnStartupSec = "10min";
        OnUnitInactiveSec = "1h";
      };
      Install.WantedBy = ["timers.target"];
    };
  };
}
