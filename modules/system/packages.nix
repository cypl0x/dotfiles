{
  pkgs,
  llm-agents,
  ...
}: let
  # glo: git log, one line per commit with refs and +/- counts
  # (home/bin/glo.sh). writeShellApplication runs shellcheck at build time.
  glo = pkgs.writeShellApplication {
    name = "glo";
    runtimeInputs = with pkgs; [git gawk less];
    text = builtins.readFile ../../home/bin/glo.sh;
  };

  # familiar-acp: the command an editor launches to use familiar (in the
  # Emacs daemon) as its ACP agent (home/bin/familiar-acp.sh).
  familiar-acp = pkgs.writeShellApplication {
    name = "familiar-acp";
    runtimeInputs = [pkgs.coreutils];
    text = builtins.readFile ../../home/bin/familiar-acp.sh;
  };

  # atuin-emacs: Atuin with "Emacs AI" where it says "Atuin AI" (box title,
  # answer label), for ß / Alt+ß in zsh (home/shell/zsh/familiar-ai.zsh),
  # whose answers come from Emacs: distinguishable from Atuin's own `?`.
  # The label is hard-coded; same-length bytes are swapped in a copy of the
  # binary (no rebuild of Atuin, whose sources would have to be fetched).
  atuin-emacs = pkgs.runCommand "atuin-emacs-${pkgs.atuin.version}" {} ''
    mkdir -p $out/bin
    cp ${pkgs.atuin}/bin/atuin $out/bin/atuin-emacs
    chmod u+w $out/bin/atuin-emacs
    ${pkgs.perl}/bin/perl -0777 -pi -e 's/Atuin AI/Emacs AI/g' $out/bin/atuin-emacs
    if grep -qa 'Atuin AI' $out/bin/atuin-emacs || ! grep -qa 'Emacs AI' $out/bin/atuin-emacs; then
      echo "atuin-emacs: label not replaced" >&2; exit 1
    fi
    $out/bin/atuin-emacs --version
  '';

  # Fresh agent harnesses from numtide/llm-agents.nix (binary cache:
  # cache.numtide.com). Keep nixpkgs.follows unset on that input so these
  # store paths match their CI builds.
  agents = llm-agents.packages.${pkgs.stdenv.hostPlatform.system};

  # Claude Desktop told to use libsecret (gnome-keyring, modules/system/
  # keyring.nix). Electron picks its secret store by desktop name and knows
  # none for Hyprland; without the flag the app does not save SSH passwords
  # or environment variables and leaves extension secrets unencrypted. The
  # desktop entry runs `claude-desktop` from PATH, so it gets the flag too.
  claude-desktop-libsecret = pkgs.symlinkJoin {
    name = "${agents.claude-desktop.name}-libsecret";
    paths = [agents.claude-desktop];
    nativeBuildInputs = [pkgs.makeWrapper];
    postBuild = ''
      rm $out/bin/claude-desktop
      makeWrapper ${agents.claude-desktop}/bin/claude-desktop $out/bin/claude-desktop \
        --add-flags --password-store=gnome-libsecret
    '';
  };
in {
  # Allow unfree packages (e.g., claude-code, antigravity-cli, grok)
  nixpkgs.config.allowUnfree = true;

  environment = {
    # Global packages available to all users
    systemPackages =
      (with pkgs; [
        aider-chat-full # CLI backing aider.el (home/doom/config.el); not in llm-agents
        alejandra # Nix code formatter
        bat
        cheat
        deadnix # Find unused Nix code
        docker-compose # podman's compose provider — see virtualisation.podman below
        eza # Modern replacement for ls (formerly exa)
        felix-fm # Tui file manager with vim-like key mapping
        fd # Fast file finder (used in Makefile)
        fzf
        git
        glo # see the let above
        atuin-emacs # ditto: ß / Alt+ß in zsh
        familiar-acp # ditto: familiar as an ACP agent
        gnumake
        glow # cli to preview markdown files
        bc # Calculator
        gh # GitHub CLI tool
        tig # Git Tui
        navi
        ollama # local models; not an llm-agents harness
        pandoc
        ripgrep
        statix # Nix linter
        starship
        sxhkd
        # tabby # disabled 2026-06-04: nixpkgs unstable's rustc rejects vendored metrics-0.22.3 (rust-lang/rust#141402). Re-enable once nixpkgs ships a fix.
        tailscale
        tealdeer
        tmux
        vim
        wl-clipboard
        xclip
        zsh-autosuggestions
        zsh-completions
      ])
      ++ (with agents; [
        # AI coding agents / harnesses (llm-agents.nix — not nixpkgs)
        antigravity-cli # Google agent CLI (gemini-cli successor; not nixpkgs antigravity)
        claude-agent-acp # ACP adapter for Claude Code; what agent-shell (Emacs) starts
        claude-code
        claude-code-router # proxy that routes Claude Code requests to other model providers
        claude-desktop-libsecret # claude-desktop with --password-store (see the let above)
        codex # OpenAI Codex CLI
        grok # xAI Grok Build (agent-shell ACP: grok agent stdio)
        kilocode-cli
        opencode
        pi
      ]);

    # Environment variables
    sessionVariables = {
      PAGER = "bat";
      # Without this, man falls back to PAGER=bat, which renders man pages
      # with bat's grid/line-numbers/"STDIN" header. The zsh man() wrapper
      # (home/shell/zsh/aliases.sh) overrides MANPAGER for pretty bat output
      # in interactive shells; this is the sane default everywhere else.
      MANPAGER = "less";
      BAT_PAGER = "less -R";
      BAT_THEME = "Doom Vibrant";
    };

    variables = {
      EDITOR = "emacsclient -nw -a ''";
    };
  };

  # Git is configured per-user in home-manager (see home/common.nix)
  # This ensures each user can have their own git identity
  programs.git.enable = true;

  # Containers: podman, not docker. Rootless by default, so a normal user's
  # containers no longer run as a root daemon's children.
  #
  # dockerCompat aliases `docker` -> podman, and dockerSocket serves
  # /run/docker.sock from podman for tools that hardcode it (testcontainers,
  # devcontainers, DOCKER_HOST). Both assert against virtualisation.docker.enable
  # — only one engine can own the name and the socket, so docker is off.
  #
  # Caveat worth knowing: the *socket* half is rootful, and the podman group that
  # guards it is root-equivalent exactly like the docker group was. Rootless
  # `podman`/`docker` CLI use does not touch it — it goes to the per-user socket
  # under $XDG_RUNTIME_DIR instead.
  #
  # docker-compose (the v2 Go binary) is podman's compose provider: podman finds
  # it on PATH, so `docker compose up` keeps working against the podman socket.
  virtualisation.podman = {
    enable = true;
    dockerCompat = true;
    dockerSocket.enable = true;
    # Container-name DNS on the default network (pulls in aardvark-dns).
    defaultNetwork.settings.dns_enabled = true;
    autoPrune = {
      enable = true;
      dates = "weekly";
    };
  };
}
