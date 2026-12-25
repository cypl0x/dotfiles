#!/usr/bin/env bash
# Print the path of the Emacs CI tests with: the released one of the flake's
# nixpkgs, with gptel (see the job "Emacs Lisp" in .github/workflows/ci.yml).
# The daily Emacs is newer, and code that works there has failed on CI.
#
# Nothing is downloaded: fails when it is not in the store.  Fetch it with
#   home/doom/test/ci-emacs.sh --fetch
set -euo pipefail
root=$(cd "$(dirname "$0")/../../.." && pwd)
offline=(--offline)
[ "${1:-}" = --fetch ] && offline=()
rev=$(jq -r '.nodes[.nodes.root.inputs.nixpkgs].locked.rev' "$root/flake.lock")
path=$(nix build --no-link --print-out-paths "${offline[@]}" --impure --expr \
  "((builtins.getFlake \"github:NixOS/nixpkgs/$rev\").legacyPackages.x86_64-linux.emacs-nox.pkgs.withPackages (p: [p.gptel]))")
echo "$path/bin/emacs"
