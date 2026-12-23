{
  config,
  lib,
  tallystick,
  ...
}:
# tallystick, agent usage at a glance (~/dev/tallystick), for wap: Claude Code's
# and Codex's limits and tokens. A user timer measures every five minutes and
# writes one record per agent to ~/.local/state/tallystick/usage; Waybar's
# custom/claude (home/hyprland/waybar/config.jsonc) prints the record with
# `tallystick waybar claude`, and a click on it toggles the panel.
{
  imports = [tallystick.homeManagerModules.default];

  programs.tallystick = lib.mkIf (config.home.username == "wap") {
    enable = true;
  };
}
