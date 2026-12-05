{
  config,
  lib,
  pkgs,
  slender,
  ...
}:
# familiar-mcp (home/doom/lisp/familiar/lean), for wap: the bridge an agent
# starts as its `emacs' MCP server, with its manual and completions. The
# sources are written for slender's Lean (4.35; ours is older), which is in
# the store already for slender, as is the compiler it was built with. Our
# stdenv otherwise: slender's would mean a second one to fetch.
let
  slenderPkgs = slender.inputs.nixpkgs.legacyPackages.${pkgs.stdenv.hostPlatform.system};
in
  lib.mkIf (config.home.username == "wap") {
    home.packages = [
      (pkgs.callPackage ./doom/lisp/familiar/lean/package.nix {
        inherit (slenderPkgs) lean4;
        leanCc = slenderPkgs.stdenv.cc;
      })
    ];
  }
