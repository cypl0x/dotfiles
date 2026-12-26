# emacs-lab: the headless Emacs lab as one command with its tools pinned.
#
# The lab (home/doom/lisp/familiar/test/lab) runs a second Emacs in a frame
# on a display of its own and sends it keys, the pointer and takes
# screenshots, so that a change can be tried like a user would without
# touching the session one works in.  Its script finds its tools on PATH or
# anywhere in the Nix store and compiles the virtual pointer on first use;
# here they are named, so it is the same lab on every machine and in CI.
#
# Emacs itself is not pinned: the lab is for the Emacs and the configuration
# one has, and takes `emacs' and `emacsclient' from PATH.
{pkgs}: let
  lab = ../home/doom/lisp/familiar/test/lab;

  # The virtual pointer: moves, clicks, scrolls and drags on a wlroots
  # compositor (wlr-virtual-pointer-unstable-v1).
  vptr = pkgs.stdenv.mkDerivation {
    pname = "vptr";
    version = "1";
    src = lab;
    nativeBuildInputs = [pkgs.wayland-scanner];
    buildInputs = [pkgs.wayland];
    buildPhase = ''
      xml=${pkgs.wlr-protocols}/share/wlr-protocols/unstable/wlr-virtual-pointer-unstable-v1.xml
      wayland-scanner client-header "$xml" vp.h
      wayland-scanner private-code "$xml" vp.c
      $CC -O1 -o vptr vptr.c vp.c -I. -lwayland-client
    '';
    installPhase = ''
      install -Dm755 vptr $out/bin/vptr
    '';
  };
in
  pkgs.writeShellApplication {
    name = "emacs-lab";
    runtimeInputs = [pkgs.cage pkgs.wtype pkgs.grim];
    text = ''
      export LAB_VPTR=${vptr}/bin/vptr
      exec ${lab}/lab.sh "$@"
    '';
  }
