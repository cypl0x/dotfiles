# easel-module: the C half of easel.el, which paints shapes for Emacs. Emacs
# loads it by path (home/emacs-deps.nix links it).
{
  lib,
  stdenv,
  emacs,
  pkg-config,
  cairo,
  pango,
}: let
  # Canvas images are the fastest way, but with cairo they show nothing before
  # Emacs' commit 1119dcc6da ("Fix drawing of canvas images in Cairo builds").
  canvas = lib.versionAtLeast emacs.version "20261206" && lib.versionOlder "20000000" emacs.version;
in
  stdenv.mkDerivation {
    pname = "easel-module";
    version = "1";
    src = ./easel.c;
    dontUnpack = true;
    nativeBuildInputs = [pkg-config];
    buildInputs = [cairo pango];
    buildPhase = ''
      runHook preBuild
      $CC -std=c11 -O2 -Wall -Wextra -Werror ${lib.optionalString canvas "-DEASEL_CANVAS"} -fPIC -shared -I${emacs}/include \
        $src -o easel-module.so $(pkg-config --cflags --libs pangocairo)
      runHook postBuild
    '';
    installPhase = ''
      runHook preInstall
      install -Dm555 easel-module.so $out/lib/easel-module.so
      runHook postInstall
    '';
  }
