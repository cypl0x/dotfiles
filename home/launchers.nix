{pkgs, ...}: {
  # walker 2.x is a thin GTK client; all data comes from the *elephant* backend
  # daemon (desktopapplications / runner / calc / clipboard providers). Without
  # elephant on PATH the client just prints "Please install elephant" and shows
  # nothing — that was the "walker keybind does nothing" bug. Both daemons are
  # started from hyprland.conf exec-once (elephant, then walker --gapplication-service).
  # elephant: walker's backend (see below). jq: used by the hyprland
  # window-switcher script.
  # brotab (bt): rofi Firefox-tab switcher (home/hyprland/scripts/firefox-tab-switcher.sh).
  home.packages = [pkgs.elephant pkgs.jq pkgs.brotab];

  # Firefox starts BroTab's mediator from this manifest.  `bt install` wrote
  # it once with the store path of that day; after a garbage collection the
  # path was gone and bt found no browser.  Written here it follows the
  # package.  (force: it replaces the file bt install left.)
  home.file.".mozilla/native-messaging-hosts/brotab_mediator.json" = {
    force = true;
    text = builtins.toJSON {
      name = "brotab_mediator";
      description = "This mediator exposes interface over TCP to control browser's tabs";
      path = "${pkgs.brotab}/bin/bt_mediator";
      type = "stdio";
      allowed_extensions = ["brotab_mediator@example.org"];
    };
  };

  # Application launchers — keyboard-first, Doom-vibrant.
  #
  # rofi stays the primary launcher on SUPER+Space (configured in
  # home/hyprland/hyprland.conf with home/hyprland/rofi/doom-vibrant.rasi).
  # These two modern alternatives are enabled side-by-side, each on its own
  # SUPER+<mod>+Space bind, so the winner can be chosen by feel. anyrun is
  # themed to Doom Vibrant here; walker ships on its defaults for now (its
  # theme schema is versioned — themed once one is chosen).
  #
  #   SUPER+Space         → rofi      (primary, themed)
  #   SUPER+SHIFT+Space   → walker
  #   SUPER+CTRL+Space    → anyrun    (themed)

  # anyrun — Rust, plugin-based, Hyprland-native.
  programs.anyrun = {
    enable = true;
    config = {
      # anyrun shows nothing without plugins — wire the useful .so's shipped
      # in the anyrun package: app launcher, calculator, shell commands.
      plugins = [
        "${pkgs.anyrun}/lib/libapplications.so"
        "${pkgs.anyrun}/lib/librink.so"
        "${pkgs.anyrun}/lib/libshell.so"
      ];
      width.fraction = 0.3;
      hideIcons = false;
      closeOnClick = true;
      showResultsImmediately = true;
    };
    extraCss = ''
      window { background: transparent; }

      #window,
      #box {
        background-color: #242730;
        border: 2px solid #51afef;
        border-radius: 12px;
      }

      #entry {
        background-color: #1c1f24;
        color: #bbc2cf;
        border: 1px solid #484854;
        border-radius: 8px;
        margin: 8px;
        padding: 8px;
      }

      #main { color: #bbc2cf; }

      .match {
        color: #bbc2cf;
        padding: 4px 8px;
        border-radius: 6px;
      }
      .match:selected {
        background-color: #51afef;
        color: #1c1f24;
      }

      .plugin.info { color: #62686e; }
    '';
  };

  # walker — Go/GTK4, very popular in Hyprland dotfiles. Daemon-backed.
  services.walker = {
    enable = true;
    settings = {
      theme = "default";
    };
  };
}
