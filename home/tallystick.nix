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
# analytics in Emacs can read them. One way only: nothing is written to inari.
let
  isWap = config.home.username == "wap";
  remote = "cypl0x@wolfhard.net";
  mirror = "${config.xdg.dataHome}/transcripts/inari";
  # --inplace: a transcript that grew keeps its inode, so tallystick reads only
  # what was appended. Only *.jsonl: the rest of ~/.claude/projects is tool
  # output nobody counts. The key is read from its file, not from an agent the
  # unit cannot see; a host that cannot be reached is tried again next time.
  sync = pkgs.writeShellApplication {
    name = "transcripts-sync-inari";
    runtimeInputs = [pkgs.rsync pkgs.openssh];
    text = ''
      mkdir -p "${mirror}/claude/projects" "${mirror}/codex/sessions"
      copy() {
        rsync --archive --compress --compress-choice=zstd --inplace --partial \
          --prune-empty-dirs --include='*/' --include='*.jsonl' --exclude='*' \
          --rsh='ssh -o BatchMode=yes -o IdentityAgent=none -o ConnectTimeout=20' \
          "${remote}:$1" "$2"
      }
      copy .claude/projects/ "${mirror}/claude/projects/"
      copy .codex/sessions/ "${mirror}/codex/sessions/"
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
      Unit.Description = "Copy the agents' transcripts from inari";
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
