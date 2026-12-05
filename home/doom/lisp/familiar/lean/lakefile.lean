import Lake
open System Lake DSL

/-! familiar-mcp: the bridge between an agent's stdio MCP server and the Unix socket Emacs
listens on (familiar-mcp-socket.el), with commands to look at Emacs's side from a shell.
A Lean lakefile, not TOML: the system calls Lean has no binding for (an AF_UNIX socket, poll,
inotify) are a C file built as an extern library.  Its one dependency, the command-line
library, is vendored under vendor/Cli, so lake fetches nothing. -/

package «familiar-mcp» where
  leanOptions := #[⟨`autoImplicit, false⟩, ⟨`relaxedAutoImplicit, false⟩]

require Cli from "vendor/Cli"

lean_lib FamiliarMcp

@[default_target]
lean_exe «familiar-mcp» where
  root := `Main

lean_exe tests where
  root := `Tests

target unix.o pkg : FilePath := do
  let oFile := pkg.buildDir / "c" / "unix.o"
  let srcJob ← inputTextFile <| pkg.dir / "c" / "unix.c"
  let weakArgs := #["-I", (← getLeanIncludeDir).toString]
  buildO oFile srcJob weakArgs #["-fPIC", "-O2", "-Wall", "-Wextra"] "cc" getLeanTrace

extern_lib libfmcpunix pkg := do
  let o ← unix.o.fetch
  buildStaticLib (pkg.staticLibDir / nameToStaticLib "fmcpunix") #[o]
