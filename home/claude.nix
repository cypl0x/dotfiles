{
  config,
  lib,
  osConfig ? {},
  pkgs,
  ...
}: let
  host = osConfig.networking.hostName or "";
  part = name: lib.optionalString (builtins.pathExists name) (builtins.readFile name);
  hooks = {
    "statusline.sh" = ./claude/statusline.sh;
    "context-watch.sh" = ./claude/context-watch.sh;
    "precompact.sh" = ./claude/precompact.sh;
    "trace-edit.sh" = ./claude/trace-edit.sh;
  };
in
  # Claude Code for the two people who use it: wap on the thinkpad, cypl0x on
  # inari.  The instructions every session reads, and the hook scripts.
  #
  # ~/.claude/settings.json is not managed: Claude Code writes it itself
  # (plugins, /config).  It names the scripts once, see home/claude/README.md.
  lib.mkIf
  (builtins.elem config.home.username [
    "wap"
    "cypl0x"
  ])
  {
    home.file =
      {
        ".claude/CLAUDE.md".text =
          builtins.readFile ./claude/CLAUDE.common.md + part (./claude + "/CLAUDE.${host}.md");
      }
      // lib.mapAttrs' (
        name: source:
          lib.nameValuePair ".claude/hooks/${name}" {
            executable = true;
            # Their tools come with them: a hook runs with whatever PATH the
            # session has, and inari's has no jq.
            text = ''
              #!${pkgs.bash}/bin/bash
              export PATH=${
                lib.makeBinPath [
                  pkgs.bash
                  pkgs.jq
                  pkgs.coreutils
                ]
              }:$PATH
              exec ${pkgs.bash}/bin/bash ${source} "$@"
            '';
          }
      )
      hooks;
  }
