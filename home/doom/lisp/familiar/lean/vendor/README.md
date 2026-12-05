# Vendored

`Cli/` is lean4-cli (MIT, leanprover/lean4-cli) at v4.30.0,
rev 6b907cf12b2e445ccb7c24bc208ef04a1f39e84c, copied so lake fetches
nothing (a metered connection, a Nix sandbox). Changed: `lean-toolchain`
says v4.35.0, the toolchain built here; the sources build unchanged.

`../FamiliarMcp/Json/` is Lean's own JSON (Apache 2.0, `Lean.Data.Json`
of Lean v4.35.0: Basic, Parser, Printer, FromToJson.Basic), renamed
modules, same `Lean.Json` namespace and API. Importing any `Lean.*`
module makes the compiled `main` call `lean_initialize()`, which links
and starts the whole compiler: 141 MB and a slower start, against 5 MB.
Changed: imports (Init's `Std.Format` instead of `Lean.Data.Format`),
`autoImplicit` on per file as in Lean's tree, and the `Name`/`NameMap`
instances and `deriving` helpers removed (they need `Lean.Name`).
