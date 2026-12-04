{
  pkgs,
  datapass,
  ...
}: {
  # ThinkPad-specific packages not included in base system

  programs._1password.enable = true;
  programs._1password-gui = {
    enable = true;
    polkitPolicyOwners = ["wap" "cypl0x"];
  };

  environment.systemPackages = with pkgs; [
    mosh

    # wacli — OpenClaw's scriptable WhatsApp CLI (whatsmeow, local SQLite FTS5).
    # From-source cgo build (see modules/pkgs/wacli.nix); pair with `wacli auth`.
    (callPackage ../../modules/pkgs/wacli.nix {})

    # mcp-nixos — MCP server exposing NixOS/nixpkgs/home-manager option &
    # package search to Claude Code. Already in nixpkgs, so no extra flake
    # input needed. Wired as a stdio server in ~/.claude.json (command:
    # "mcp-nixos"), replacing the old broken HTTP config.
    mcp-nixos

    # Browsers
    vivaldi

    # Privacy and VPN
    proton-vpn # renamed from protonvpn-gui

    # Email
    # fastmail-desktop  # removed: electron app (electron_41)
    hydroxide

    # LaTeX full suite
    texliveFull # replaces deprecated texlive.combined.scheme-full

    # Partitioning tools
    parted
    gparted

    # Network analysis and monitoring
    wireshark
    vnstat      # persistent network traffic statistics (service below)
    bandwhich   # per-process bandwidth (sudo bandwhich)
    nethogs     # per-process network usage (sudo nethogs)

    # iOS device management (additional tools beyond usbmuxd)
    libimobiledevice
    ifuse

    # Rust development
    rustup

    # Process viewer
    procs

    # Ad-hoc power auditing (TLP owns the persistent tunables; this is just the
    # interactive report — `sudo powertop`).
    powertop

    # Password manager
    datapass.packages.${pkgs.stdenv.hostPlatform.system}.default

    # X11 tools for Emacs and window management
    xdotool
    # kdotool  # Disabled: fails to compile in nixpkgs unstable (Rust compatibility issue)
    xprop
    xwininfo
    dotool
    wtype # Wayland virtual-keyboard input, no uinput needed
    wmctrl

    # Webcam tools
    v4l-utils

    # Git GUI
    #gitbutler # turbo-unwrapped broken

    # node(js) npm, npx, etc.
    nodejs_24

    # Nextcloud desktop sync client
    nextcloud-client

    # Telegram Desktop Client
    telegram-desktop

    # Bitwarden Password Manager
    # bitwarden-desktop  # removed: pins EOL electron_39 (39.8.10)
    bitwarden-cli
    # _1password-gui
    # _1password-cli

    # Notion
    # anytype  # removed: electron app (electron_41)
    planify

    # opera
    chromium
    google-chrome

    # vim mode for Firefox
    tridactyl-native

    # AnyType login key needs a Secret Service — now provided system-wide by
    # modules/system/keyring.nix (gnome-keyring + gcr), not by these packages.
    # https://github.com/anyproto/anytype-ts/issues/729#issuecomment-2799841750

    cmake

    # Mail (mu, mu4e, isync, offlineimap): modules/system/mail.nix

    wezterm
    ghostty
    kitty
    alacritty
    rio # GPU-accelerated terminal (Rust); Doom Vibrant config in home/terminals
    warp-terminal # Warp (latest); Doom Vibrant theme in ~/.warp/themes

    nil # nix lsp server

    # Flutter and Dart: ./flutter.nix

    # multi messenger meta messenger (WhatsApp, Telegram, Signal, Discord, etc.)
    beeper

    # cherry-studio  # removed: pins EOL electron_40 (40.10.5)

    # super-productivity  # removed: electron app (electron_41)
    readest
    varia

    zed-editor

    # home-assistant # https://github.com/cassidyjames/butler
  ];

  # vnstat: persistent per-interface traffic statistics.  The daemon samples
  # /sys/class/net every 30 s and writes 5-min/hourly/daily/monthly totals
  # to /var/lib/vnstat/.  Query: vnstat -i wlp2s0 --json d (daily JSON),
  # vnstat -h (hourly), vnstat -m (monthly).  Used by +desktop.el datapass
  # dashboard for historical bandwidth charts.
  services.vnstat.enable = true;
}
