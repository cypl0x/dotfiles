{
  config,
  lib,
  pkgs,
  neomacs,
  ...
}:
# NEO Emacs (github.com/eval-exec/neomacs, Emacs's C core rewritten in Rust)
# as a second Emacs for testing, beside the main one, with the same Doom
# config.  Nothing here shadows `emacs' or `emacsclient':
#
#   neomacs             NEO Emacs v0.0.22 running ~/.config/doom, its Doom
#                       build in ~/.local/share/neomacs-doom (the package
#                       checkouts are the main Emacs's, linked: nothing is
#                       cloned twice), server name "neomacs"
#   neomacs-doom-sync   `doom sync' for it (byte-compiles the packages with
#                       NEO Emacs; run once after a switch, and after
#                       `doom sync' changes packages)
#
# The release is prebuilt in eval-exec.cachix.org (modules/system/nix-common.nix).
lib.mkIf (config.home.username == "wap") (let
  neo = neomacs.packages.${pkgs.stdenv.hostPlatform.system}.default;
  local = "${config.xdg.dataHome}/neomacs-doom/";
  # The Mesa it was built with (already part of the package).
  inherit (neomacs.inputs.nixpkgs.legacyPackages.${pkgs.stdenv.hostPlatform.system}) mesa;
  # The grammars the main Emacs gets from Nix (home/common.nix).
  grammars = (pkgs.emacsPackagesFor pkgs.emacs-git-pgtk).treesit-grammars.with-grammars (g: [
    g.tree-sitter-zig
    g.tree-sitter-lua
  ]);
  setup = ''
    local=${lib.escapeShellArg local}
    mkdir -p "$local/straight"
    # The main Emacs's package checkouts, shared (builds stay separate).
    [ -e "$local/straight/repos" ] || ln -s "$HOME/.config/emacs/.local/straight/repos" "$local/straight/repos"
    export DOOMLOCALDIR="$local" NEOMACS_DOOM=1
    # Tree-sitter grammars: the main Emacs's, those it installed and those
    # from Nix (lisp/+neomacs.el).  Else each such file asks to install one.
    export NEOMACS_GRAMMARS="$HOME/.config/emacs/.local/etc/tree-sitter:${grammars}/lib"
    # Upstream defaults to RUST_LOG=info: some 125 KB/s into the terminal while
    # you work (205 MB in half an hour), each line written as it happens, so
    # a busy terminal makes neomacs wait.  Warnings and errors only; set
    # RUST_LOG yourself for more.
    export RUST_LOG="''${RUST_LOG:-warn}"
    # OpenGL through its own Mesa, as the package does for Vulkan.  Else it
    # loads the system's EGL drivers: Mesa there may need a newer glibc than
    # the one neomacs brings (2.43 against 2.42 on 2026-12-25), and with
    # NVIDIA's alone neomacs ends at the start ("GPU adapter worker exited
    # without a result").
    export __EGL_VENDOR_LIBRARY_FILENAMES="''${__EGL_VENDOR_LIBRARY_FILENAMES:-${mesa}/share/glvnd/egl_vendor.d/50_mesa.json}"
  '';
in {
  home.packages = [
    (pkgs.writeShellScriptBin "neomacs" ''
      ${setup}
      exec ${neo}/bin/neomacs --init-directory "$HOME/.config/emacs" "$@"
    '')
    (pkgs.writeShellScriptBin "neomacs-doom-sync" ''
      ${setup}
      export EMACS=${neo}/bin/neomacs
      exec "$HOME/.config/emacs/bin/doom" sync "$@"
    '')
  ];
})
