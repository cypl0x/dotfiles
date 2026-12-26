{
  description = "nix flake dotfiles";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    # Prebuilt nix-index DB (Hydra-generated, refreshed regularly). Gives comma
    # full coverage — including unfree pkgs like claude-code — with no local
    # `nix-index` run. Ships its own `comma` wrapper bound to the DB.
    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    datapass.url = "github:cypl0x/datapass";
    blog = {
      url = "github:cypl0x/blog";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-openclaw.url = "github:openclaw/nix-openclaw";
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    authentik-nix = {
      url = "github:nix-community/authentik-nix/65952f8360754a8aa5507f8c345ed3d256212ccb";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Vellumory, the PDF reader for Emacs (home/vellumory.nix), at a release
    # tag or a main commit with green CI (now: 38b7398, main 2026-12-25, 64
    # past v0.1.7: qpdf in the archives, book view, EPUB contents, sidebar
    # toggle, annotation notes in a window, encrypted and gzipped PDFs);
    # to upgrade, change the ref here and the :pin in
    # home/doom/packages.el. With its own nixpkgs, not ours: its worker is
    # built and tested against that one.
    vellumory.url = "github:cypl0x/vellumory/38b739822d65bd58314dc1cf2756f42a88179e0d";
    # AI coding agent CLIs (auto-bumped upstream). Prefer this over stale
    # nixpkgs packages for harnesses like grok/claude-code. Do not set
    # inputs.nixpkgs.follows — keep numtide's pinned nixpkgs so their
    # binary cache hits (cache.numtide.com; see modules/system/nix-common.nix).
    # Consumed in modules/system/packages.nix via specialArgs.
    llm-agents.url = "github:numtide/llm-agents.nix";
    # NEO Emacs (Rust core), a second Emacs for testing beside the main one
    # (home/neomacs.nix).  No follows: its own nixpkgs keeps upstream's
    # Cachix (eval-exec.cachix.org) hits; releases are cached there (v0.0.22), main is not.
    neomacs.url = "github:eval-exec/neomacs/7bde082a594000f974b95abaf283de3c5dd7a3c6";
    # slender, the Lean 4 mode (home/slender.nix). Its Lisp and Doom module load
    # live from the checkout (home/doom/init.el); this pins only the server.
    # To take the latest main: `nix flake update slender`, then nrs.
    slender.url = "github:cypl0x/slender";
    # tallystick, agent usage at a glance (home/tallystick.nix): the collector
    # behind Waybar's custom/claude and the panel its click opens. No follows:
    # it needs a newer Lean than nixos-unstable has.
    # To take the latest main: `nix flake update tallystick`, then nrs.
    tallystick.url = "github:cypl0x/tallystick";
  };

  outputs = inputs @ {
    nixpkgs,
    home-manager,
    treefmt-nix,
    datapass,
    blog,
    nix-openclaw,
    disko,
    emacs-overlay,
    ...
  }: let
    system = "x86_64-linux";
    pkgs = nixpkgs.legacyPackages.${system};

    # treefmt configuration
    treefmtEval = treefmt-nix.lib.evalModule pkgs {
      projectRootFile = "flake.nix";
      programs = {
        alejandra.enable = true; # nix formatter
        deadnix.enable = true; # nix: remove dead code
        statix.enable = true; # nix: anti-pattern linter
        stylua.enable = true; # lua formatter (wezterm.lua etc.)
        shellcheck = {
          enable = true;
        };
        shfmt = {
          enable = true;
          indent_size = 2;
        };
      };
      settings.formatter = {
        shellcheck = {
          includes = ["*.sh"];
          excludes = ["home/shell/zsh/completions.sh"];
        };
        shfmt = {
          includes = ["*.sh"];
          excludes = ["home/shell/zsh/completions.sh"];
        };
      };
    };

    # The headless Emacs lab with its tools pinned: see the file.
    emacsLab = import ./pkgs/emacs-lab.nix {inherit pkgs;};

    mkRepoCheck = {
      name,
      nativeBuildInputs,
      script,
      writable ? false,
    }:
      pkgs.runCommand name {
        inherit nativeBuildInputs;
        src = ./.;
      } ''
        cp -r $src source
        ${
          if writable
          then "chmod -R u+w source"
          else ""
        }
        cd source
        ${script}
        touch $out
      '';

    hmBaseUsers = {
      cypl0x = import ./home/cypl0x.nix;
      wap = import ./home/wap.nix;
      root = import ./home/root.nix;
      proxy = import ./home/proxy.nix;
    };
  in {
    # `nix run .#emacs-lab -- start`, or `emacs-lab` on the thinkpad.
    packages.${system}.emacs-lab = emacsLab;

    nixosConfigurations = {
      # ThinkPad laptop configuration (using unstable)
      thinkpad = nixpkgs.lib.nixosSystem {
        inherit system;
        specialArgs = {
          inherit datapass;
          inherit (inputs) llm-agents;
        };
        modules = [
          ./hosts/thinkpad
          inputs.nix-index-database.nixosModules.nix-index
          # The second names the commit of Emacs master that is built: see
          # the file for why emacs-overlay's own is not taken.
          {
            nixpkgs.overlays = [
              emacs-overlay.overlays.default
              (import ./modules/overlays/emacs-master.nix)
            ];
          }
          {environment.systemPackages = [emacsLab];}
          home-manager.nixosModules.home-manager
          {
            home-manager = {
              useGlobalPkgs = true;
              useUserPackages = true;
              # Move pre-existing unmanaged dotfiles aside instead of aborting
              # activation when a home.file target already exists on disk.
              backupFileExtension = "bak";
              extraSpecialArgs = {inherit (inputs) vellumory neomacs slender tallystick;};
              sharedModules = [
                ./home/vellumory.nix
                ./home/slender.nix
                ./home/tallystick.nix
                ./home/familiar-mcp.nix
                ./home/neomacs.nix
                ./home/kitty-thinkpad.nix
                ./home/terminals.nix
                ./home/yazi.nix
                ./home/launchers.nix
                ./home/tridactyl.nix
                ./home/firefox.nix
                ./home/hyprland.nix
                ./home/gtk.nix
                ./home/helix.nix
                ./home/zellij.nix
              ];
              users = hmBaseUsers;
            };
          }
        ];
      };

      # Hetzner Dedicated AX41-NVMe (Finnland, HEL1)
      inari = nixpkgs.lib.nixosSystem {
        inherit system;
        specialArgs = {
          inherit blog;
          inherit (inputs) llm-agents;
        };
        modules = [
          inputs."authentik-nix".nixosModules.default
          inputs.nix-index-database.nixosModules.nix-index
          ./hosts/inari
          # emacs-overlay supplies emacs-git-pgtk used by home/common.nix (shared
          # across hosts). openclaw overlay is inari-specific.
          {
            nixpkgs.overlays = [
              nix-openclaw.overlays.default
              emacs-overlay.overlays.default
            ];
          }
          disko.nixosModules.disko
          home-manager.nixosModules.home-manager
          {
            home-manager = {
              useGlobalPkgs = true;
              useUserPackages = true;
              backupFileExtension = "bak";
              users =
                hmBaseUsers
                // {
                  proxy = {
                    imports = [
                      ./home/proxy.nix
                      ./home/proxy-openclaw.nix
                      nix-openclaw.homeManagerModules.openclaw
                    ];
                  };
                  fabian = import ./home/fabian.nix;
                  raphael = import ./home/raphael.nix;
                };
            };
          }
        ];
      };
    };

    # Formatting with treefmt
    formatter.${system} = treefmtEval.config.build.wrapper;

    # Checks and lints
    checks.${system} = {
      formatting = mkRepoCheck {
        name = "treefmt-check";
        nativeBuildInputs = [treefmtEval.config.build.wrapper];
        writable = true;
        script = ''
          treefmt --no-cache --fail-on-change
        '';
      };

      statix = mkRepoCheck {
        name = "statix-check";
        nativeBuildInputs = [pkgs.statix];
        script = ''
          statix check
        '';
      };

      deadnix = mkRepoCheck {
        name = "deadnix-check";
        nativeBuildInputs = [pkgs.deadnix];
        script = ''
          deadnix --fail
        '';
      };

      shellcheck = mkRepoCheck {
        name = "shellcheck-check";
        nativeBuildInputs = [pkgs.shellcheck pkgs.fd];
        script = ''
          # Exclude completions.sh as it uses zsh-specific syntax (shellcheck doesn't support zsh)
          fd -e sh --exclude 'home/shell/zsh/completions.sh' -x shellcheck {}
        '';
      };

      elisp-format = mkRepoCheck {
        name = "elisp-format-check";
        nativeBuildInputs = [pkgs.emacs];
        script = ''
          ./home/bin/elisp-qa format-check
        '';
      };

      elisp-lint = mkRepoCheck {
        name = "elisp-lint-check";
        nativeBuildInputs = [pkgs.emacs];
        script = ''
          ./home/bin/elisp-qa lint
        '';
      };

      elisp-no-anon = mkRepoCheck {
        name = "elisp-no-anon-check";
        nativeBuildInputs = [pkgs.emacs];
        script = ''
          ./home/bin/elisp-qa lint-no-anon
        '';
      };

      markdownlint = mkRepoCheck {
        name = "markdownlint-check";
        nativeBuildInputs = [pkgs.markdownlint-cli pkgs.fd];
        # Not vendor/: other people's files keep their own style.
        script = ''
          fd -e md --exclude vendor -x markdownlint {}
        '';
      };

      # Desktop configs — catch the runtime-only breakages that a normal Nix
      # build never sees (Hyprland rejects an option at load; waybar refuses
      # GTK-invalid CSS or bad Pango markup). Runs on `nix flake check`.
      desktop-configs = mkRepoCheck {
        name = "desktop-configs-check";
        nativeBuildInputs = [pkgs.hyprland pkgs.jq pkgs.lua5_4];
        script = ''
          export XDG_RUNTIME_DIR="$TMPDIR" HOME="$TMPDIR"

          echo "→ Hyprland --verify-config"
          Hyprland --verify-config -c home/hyprland/hyprland.conf 2>&1 | tee hypr.log || true
          if grep -qiE "config error|invalid dispatcher|does not exist" hypr.log; then
            echo "✗ Hyprland config has errors"; exit 1
          fi

          # The Lua config (hyprlang goes in Hyprland 0.57): Hyprland's own
          # checker, then the same settings, binds and rules as the .conf, in
          # the same order (the checker doesn't see dispatcher arguments).
          echo "→ Hyprland --verify-config (Lua)"
          Hyprland --verify-config -c home/hyprland/hyprland.lua 2>&1 | tee "$TMPDIR/hypr-lua.log" || true
          grep -q "config ok" "$TMPDIR/hypr-lua.log" || { echo "✗ hyprland.lua has errors"; exit 1; }
          echo "→ hyprland.lua says what hyprland.conf says"
          lua home/hyprland/test/conf-lua-equiv.lua home/hyprland/hyprland.conf home/hyprland/hyprland.lua

          echo "→ waybar config.jsonc is valid JSON"
          # strip // line comments, then parse with jq
          sed 's://.*$::' home/hyprland/waybar/config.jsonc | jq empty

          echo "→ waybar: no GTK-invalid 8-digit hex in CSS"
          if grep -RnE '#[0-9a-fA-F]{8}\b' home/hyprland/waybar/*.css; then
            echo "✗ GTK CSS cannot parse #RRGGBBAA — use rgba()"; exit 1
          fi

          echo "→ waybar: no double-hash Pango colours in JSONC"
          if grep -RnE "color='##" home/hyprland/waybar/config.jsonc; then
            echo "✗ Pango markup color needs a single # (##51afef → #51afef)"; exit 1
          fi

          echo "✓ desktop configs OK"
        '';
      };
    };

    devShells.${system}.default = pkgs.mkShell {
      packages =
        [
          treefmtEval.config.build.wrapper
        ]
        ++ (with pkgs; [
          gnumake
          alejandra
          deadnix
          statix
          fd
          shellcheck
          shfmt
          emacs
          markdownlint-cli
        ]);
    };
  };
}
