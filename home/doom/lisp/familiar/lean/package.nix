# familiar-mcp: the stdio bridge to Emacs's MCP socket (see lakefile.lean).
# Called with the Lean the sources are written for and the C compiler that
# Lean was built with, whose libstdc++ its runtime needs (home/familiar-mcp.nix);
# lake fetches nothing (vendor/README.md).
{
  lib,
  stdenv,
  lean4,
  leanCc ? stdenv.cc,
  installShellFiles,
}:
stdenv.mkDerivation {
  pname = "familiar-mcp";
  version = "0.1.0";

  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.difference ./. (lib.fileset.unions [
      (lib.fileset.maybeMissing ./.lake)
      (lib.fileset.maybeMissing ./vendor/Cli/.lake)
      ./package.nix
    ]);
  };

  nativeBuildInputs = [lean4 installShellFiles];

  buildPhase = ''
    runHook preBuild
    export HOME=$TMPDIR
    # lake compiles and links with `cc'
    export PATH=${leanCc}/bin:$PATH
    lake build familiar-mcp tests
    runHook postBuild
  '';

  doCheck = true;
  checkPhase = ''
    runHook preCheck
    .lake/build/bin/tests
    runHook postCheck
  '';

  # The manual and the completions come from the command tree itself.
  installPhase = ''
    runHook preInstall
    install -Dm755 .lake/build/bin/familiar-mcp $out/bin/familiar-mcp
    $out/bin/familiar-mcp man > familiar-mcp.1
    installManPage familiar-mcp.1
    installShellCompletion --cmd familiar-mcp \
      --bash <($out/bin/familiar-mcp completion bash) \
      --zsh <($out/bin/familiar-mcp completion zsh) \
      --fish <($out/bin/familiar-mcp completion fish)
    runHook postInstall
  '';

  meta = {
    description = "Bridge between an agent's stdio MCP server and Emacs's MCP socket";
    license = lib.licenses.gpl3Plus;
    mainProgram = "familiar-mcp";
    platforms = lib.platforms.linux;
  };
}
