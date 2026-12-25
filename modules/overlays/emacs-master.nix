# Emacs master at a commit of our own choosing, for the thinkpad.
#
# emacs-overlay follows master by a record of its own, and that record has
# stood at 2026-12-04 for weeks: one day before canvas images were fixed for
# cairo builds (Emacs commit 1119dcc6da), which easel paints into
# (home/doom/lisp/easel). So the commit is named here, from the GitHub
# mirror, and everything else about the package stays emacs-overlay's.
#
# To move it: a newer commit of master, its date as the version, and the hash
# `nix flake prefetch github:emacs-mirror/emacs/REV` prints. When
# emacs-overlay follows master again, this file and its line in flake.nix go.
final: prev: let
  rev = "e7d781cdc130774dbbb009b1c2e0cdfda9eb648c";
  version = "20261225.0";
  emacs = prev.emacs-git-pgtk.overrideAttrs (old: {
    name = "emacs-git-pgtk-${version}";
    inherit version;
    src = prev.fetchFromGitHub {
      owner = "emacs-mirror";
      repo = "emacs";
      inherit rev;
      hash = "sha256-wlHVJUIiEcRUyk9PUehXluXhLnSBOW3LZOEn71JxEBE=";
    };
    # emacs-overlay writes its commit into `emacs-repository-version'.
    postPatch = builtins.replaceStrings [old.src.rev] [rev] old.postPatch;
    # Packages built for Emacs are built for this one.
    passthru =
      old.passthru
      // {
        pkgs = (final.emacsPackagesFor emacs).overrideScope (_: _: {inherit emacs;});
      };
  });
in {
  emacs-git-pgtk = emacs;
}
