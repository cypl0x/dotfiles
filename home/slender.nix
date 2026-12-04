{
  config,
  lib,
  pkgs,
  slender,
  ...
}:
# slender, the Lean 4 mode for Emacs (~/dev/slender-mode), for wap: its server
# on PATH, wrapped with the Lean it was built with, so the Doom module
# (`:lang (lean +slender +lsp)' in home/doom/init.el) finds it by
# `executable-find' before any build in the checkout. Built with its own
# nixpkgs, not ours: the server is tested against that Lean.
lib.mkIf (config.home.username == "wap") {
  home.packages = [slender.packages.${pkgs.stdenv.hostPlatform.system}.slender];
}
