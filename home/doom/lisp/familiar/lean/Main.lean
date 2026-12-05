import Cli
import FamiliarMcp.Json.Parser
import FamiliarMcp.Json.Printer
import FamiliarMcp.Json.FromToJson
import FamiliarMcp

/-! `familiar-mcp`: the command.  The tree below is what the parser reads, what `--help` shows,
what the shells complete and what the manual documents (`FamiliarMcp.Docs`). -/
open Lean Cli FamiliarMcp

/-! ## Typed values -/

/-- Where `setup claude` registers the server. -/
inductive Scope where
  | user | «local» | project
  deriving Inhabited, BEq

instance : ParseableType Scope where
  name := "user|local|project"
  parse?
    | "user" => some .user
    | "local" => some .local
    | "project" => some .project
    | _ => none

def Scope.name : Scope → String
  | .user => "user" | .local => "local" | .project => "project"

/-- A shell completion is written for. -/
inductive Shell where
  | bash | zsh | fish
  deriving Inhabited

instance : ParseableType Shell where
  name := "bash|zsh|fish"
  parse?
    | "bash" => some .bash
    | "zsh" => some .zsh
    | "fish" => some .fish
    | _ => none

/-! ## Where things are -/

/-- Emacs's server directory: `$XDG_RUNTIME_DIR/emacs`, else `/tmp/emacsUID`, as server.el has it. -/
def socketDir : IO System.FilePath := do
  match ← IO.getEnv "XDG_RUNTIME_DIR" with
  | some d => return System.FilePath.mk d / "emacs"
  | none =>
    let status ← IO.FS.readFile "/proc/self/status"
    let uid := (status.splitOn "\n").findSome? fun l =>
      if l.startsWith "Uid:" then ((l.drop 4).trimAscii.toString.splitOn "\t").head? else none
    return System.FilePath.mk s!"/tmp/emacs{uid.getD "0"}"

/-- The Emacs server's name: `--server`, else `$FAMILIAR_MCP_SERVER`, else "server". -/
def serverName (p : Parsed) : IO String := do
  if let some f := p.flag? "server" then return f.as! String
  return (← IO.getEnv "FAMILIAR_MCP_SERVER").getD "server"

/-- The socket: `--socket`, else NAME.mcp in Emacs's server directory. -/
def socketPath (p : Parsed) : IO System.FilePath := do
  if let some f := p.flag? "socket" then return f.as! String
  return (← socketDir) / s!"{← serverName p}.mcp"

def cacheFile (socket : System.FilePath) : IO System.FilePath := do
  let base ← match ← IO.getEnv "XDG_CACHE_HOME" with
    | some d => pure (System.FilePath.mk d)
    | none => pure (System.FilePath.mk ((← IO.getEnv "HOME").getD "/tmp") / ".cache")
  return base / "familiar-mcp" / s!"{socket.fileStem.getD "server"}.json"

/-! ## Output -/

def err (msg : String) : IO Unit := IO.eprintln s!"familiar-mcp: {msg}"

/-- Whether to colour: a terminal, and `NO_COLOR` unset. -/
def colour : IO Bool := do
  return (← Sys.isatty .stdout) && (← IO.getEnv "NO_COLOR").isNone

def paint (on : Bool) (code s : String) : String := if on then s!"\x1b[{code}m{s}\x1b[0m" else s

/-- A duration in nanoseconds as text, one decimal: µs below a millisecond, ms above. -/
def usText (ns : Nat) : String :=
  let one (n unit : Nat) (name : String) := s!"{n / unit}.{n / (unit / 10) % 10} {name}"
  if ns < 1000000 then one ns 1000 "µs" else one ns 1000000 "ms"

/-- Connect, or say why not and fail. -/
def withEmacs (p : Parsed) (k : Client.Conn → IO UInt32) : IO UInt32 := do
  let path ← socketPath p
  match ← Client.connect path with
  | .error e => err e.describe; return 1
  | .ok c =>
    try k c finally Client.close c

/-- A request's result, or say what went wrong. -/
def ask (c : Client.Conn) (method : String) (extra : List (String × Json) := [])
    (timeoutMs : Nat := 10000) : IO (Option (Json × Client.Conn)) := do
  match ← c.request method extra timeoutMs with
  | .error e => err e.describe; return none
  | .ok (j, c) =>
    match j.getObjVal? "error" with
    | .ok e =>
      err s!"Emacs refused {method}: {(e.getObjValAs? String "message").toOption.getD e.compress}"
      return none
    | .error _ => return some (j.getObjValD "result", c)

/-- The tools Emacs offers. -/
def toolsOf (c : Client.Conn) : IO (Option (Array Json × Client.Conn)) := do
  let some (r, c) ← ask c "tools/list" | return none
  return some ((r.getObjValAs? (Array Json) "tools").toOption.getD #[], c)

/-! ## Commands -/

def runServe (p : Parsed) : IO UInt32 := do
  if (← Sys.isatty .stdin) && !p.hasFlag "force" then
    err "serve speaks MCP on stdin and stdout, for an agent to start it.\n  Register it: familiar-mcp setup claude\n  Look at Emacs's side: familiar-mcp status (or tools, call, eval)\n  Run it here anyway: familiar-mcp serve --force"
    return 2
  let socket ← socketPath p
  let cache ← if p.hasFlag "no-cache" then pure none else some <$> cacheFile socket
  Run.serve {
    socket
    cacheFile := cache
    waitMs := (p.flag! "wait" |>.as! Nat) * 1000
    verbose := p.hasFlag "verbose" }

def runStatus (p : Parsed) : IO UInt32 := do
  let path ← socketPath p
  let c ← colour
  let row (k v : String) := IO.println s!"{paint c "1" (k.pushn ' ' (10 - k.length))}{v}"
  match ← Client.connect path with
  | .error e =>
    row "Emacs" (paint c "31" "not reachable")
    row "Why" e.describe
    let cache ← cacheFile path
    if ← cache.pathExists then
      row "Cache" s!"{cache}: agents still start and see Emacs's tools; calls say Emacs is away"
    return 1
  | .ok conn =>
    try
      let t0 ← IO.monoNanosNow
      let some (d, conn) ← ask conn "server/discover" | return 1
      let t1 ← IO.monoNanosNow
      let some (tools, _) ← toolsOf conn | return 1
      let info := (d.getObjValD "_meta").getObjValD "io.modelcontextprotocol/serverInfo"
      let versions := (d.getObjValAs? (Array String) "supportedVersions").toOption.getD #[]
      let names := tools.filterMap fun t => (t.getObjValAs? String "name").toOption
      if p.hasFlag "json" then
        IO.println (Json.mkObj [("socket", toJson path.toString), ("server", info),
          ("supportedVersions", toJson versions), ("tools", toJson names),
          ("discoverMicroseconds", toJson ((t1 - t0) / 1000))]).compress
      else
        row "Emacs" (paint c "32" s!"listening on {path}")
        row "Server" s!"{(info.getObjValAs? String "title").toOption.getD "?"} ({(info.getObjValAs? String "name").toOption.getD "?"} {(info.getObjValAs? String "version").toOption.getD ""})"
        row "Protocol" s!"{versions.toList.head?.getD "?"} (also {", ".intercalate versions.toList.tail})"
        row "Tools" s!"{names.size}: {", ".intercalate names.toList}"
        row "Answer" s!"{usText (t1 - t0)} for server/discover"
      return 0
    finally Client.close conn

def mark (t : Json) : String :=
  let ann := t.getObjValD "annotations"
  let b (k : String) := (ann.getObjValAs? Bool k).toOption.getD false
  if b "readOnlyHint" then "read" else if b "destructiveHint" then "CHANGES" else "edits"

def runTools (p : Parsed) : IO UInt32 := do
  if p.hasFlag "names" then
    -- for completion: quiet, nothing on failure
    match ← Client.connect (← socketPath p) with
    | .error _ => return 1
    | .ok c =>
      match ← c.request "tools/list" [] 2000 with
      | .ok (j, _) =>
        let tools := ((j.getObjValD "result").getObjValAs? (Array Json) "tools").toOption.getD #[]
        for t in tools do IO.println ((t.getObjValAs? String "name").toOption.getD "")
        Client.close c; return 0
      | .error _ => Client.close c; return 1
  withEmacs p fun conn => do
    let some (tools, _) ← toolsOf conn | return 1
    if p.hasFlag "json" then
      IO.println (Json.arr tools).pretty; return 0
    let c ← colour
    match (p.variableArgsAs! String)[0]? with
    | some name =>
      let some t := tools.find? (fun t => (t.getObjValAs? String "name").toOption == some name)
        | err s!"Emacs offers no tool {name}"; return 1
      IO.println s!"{paint c "1" name} ({mark t})\n  {(t.getObjValAs? String "description").toOption.getD ""}"
      let schema := t.getObjValD "inputSchema"
      let required := (schema.getObjValAs? (Array String) "required").toOption.getD #[]
      match schema.getObjValD "properties" with
      | .obj kvs =>
        IO.println "\nParameters:"
        for (k, v) in kvs.toArray do
          let ty := (v.getObjValAs? String "type").toOption.getD "?"
          let req := if required.contains k then "" else ", optional"
          IO.println s!"  {paint c "1" k} ({ty}{req})\n      {(v.getObjValAs? String "description").toOption.getD ""}"
      | _ => pure ()
      return 0
    | none =>
      let width := tools.foldl (fun w t => max w ((t.getObjValAs? String "name").toOption.getD "").length) 0
      for t in tools do
        let name := (t.getObjValAs? String "name").toOption.getD ""
        let desc := (t.getObjValAs? String "description").toOption.getD ""
        let short := match desc.splitOn ". " with | s :: _ => s | [] => desc
        IO.println s!"{paint c "1" (name.pushn ' ' (width - name.length))}  {(mark t).pushn ' ' (7 - (mark t).length)}  {short}"
      return 0

/-- A `key=value` argument as JSON, typed by the tool's schema. -/
def argValue (schema : Json) (kv : String) : Except String (String × Json) := do
  let some i := kv.toList.idxOf? '=' | throw s!"{kv}: expected KEY=VALUE"
  let k := String.ofList (kv.toList.take i)
  let v := String.ofList (kv.toList.drop (i + 1))
  let ty := (((schema.getObjValD "properties").getObjValD k).getObjValAs? String "type").toOption
  match ty with
  | some "integer" =>
    match v.toInt? with
    | some n => return (k, toJson n)
    | none => throw s!"{k} is an integer, not {v}"
  | some "number" =>
    match Json.parse v with
    | .ok (.num n) => return (k, .num n)
    | _ => throw s!"{k} is a number, not {v}"
  | some "boolean" =>
    match v with
    | "true" => return (k, true)
    | "false" => return (k, false)
    | _ => throw s!"{k} is true or false, not {v}"
  | _ => return (k, toJson v)

/-- Call `name` with `args` and print what it gave. -/
def callTool (conn : Client.Conn) (name : String) (args : Json) (timeoutMs : Nat) : IO UInt32 := do
  let some (r, _) ← ask conn "tools/call" [("name", toJson name), ("arguments", args)] timeoutMs
    | return 2
  let (text, isError) := Client.toolText r
  if isError then
    err text; return 1
  IO.print (if text.endsWith "\n" then text else text ++ "\n")
  return 0

def runCall (p : Parsed) : IO UInt32 := withEmacs p fun conn => do
  let name := p.positionalArg! "TOOL" |>.as! String
  let some (tools, conn) ← toolsOf conn | return 1
  let some t := tools.find? (fun t => (t.getObjValAs? String "name").toOption == some name)
    | err s!"Emacs offers no tool {name} (familiar-mcp tools lists them)"; return 1
  let schema := t.getObjValD "inputSchema"
  let mut fields : List (String × Json) := []
  if let some f := p.flag? "json" then
    match Json.parse (f.as! String) with
    | .ok (.obj kvs) => fields := kvs.toList
    | _ => err "--json takes a JSON object"; return 2
  for kv in p.variableArgsAs! String do
    match argValue schema kv with
    | .ok (k, v) => fields := (fields.filter (·.1 != k)) ++ [(k, v)]
    | .error e => err e; return 2
  callTool conn name (Json.mkObj fields) ((p.flag! "timeout" |>.as! Nat) * 1000)

def runEval (p : Parsed) : IO UInt32 := withEmacs p fun conn => do
  let words := p.variableArgsAs! String
  let code ← if words == #["-"] then (do let s ← IO.getStdin; s.readToEnd) else pure (" ".intercalate words.toList)
  if code.trimAscii.isEmpty then err "no code: familiar-mcp eval '(+ 1 2)' (or - to read it)"; return 2
  let some (tools, conn) ← toolsOf conn | return 1
  unless tools.any (fun t => (t.getObjValAs? String "name").toOption == some "eval_elisp") do
    err "Emacs doesn't offer eval_elisp: add eval to familiar-mcp-powers"
    return 1
  callTool conn "eval_elisp" (Json.mkObj [("code", toJson code)]) ((p.flag! "timeout" |>.as! Nat) * 1000)


def stats (xs : Array Nat) : String :=
  let s := xs.qsort (· < ·)
  let quant (q : Float) := s[(q * (s.size - 1).toFloat).toUInt64.toNat]!
  s!"min {usText s[0]!}, median {usText (quant 0.5)}, p95 {usText (quant 0.95)}, max {usText s[s.size - 1]!}"

def runBench (p : Parsed) : IO UInt32 := withEmacs p fun conn => do
  let n := max 1 (p.flag! "count" |>.as! Nat)
  let mut conn := conn
  for _ in [0:10] do
    let some (_, c) ← ask conn "server/discover" | return 1
    conn := c
  let mut times : Array Nat := #[]
  for _ in [0:n] do
    let t0 ← IO.monoNanosNow
    let some (_, c) ← ask conn "server/discover" | return 1
    times := times.push ((← IO.monoNanosNow) - t0)
    conn := c
  IO.println s!"socket, one connection: {n} requests: {stats times}"
  if p.hasFlag "compare" then
    let m := min n 50
    let server ← serverName p
    let mut spawned : Array Nat := #[]
    for _ in [0:m] do
      let t0 ← IO.monoNanosNow
      let out ← IO.Process.output { cmd := "emacsclient", args := #["-s", server, "-e", "nil"] }
      if out.exitCode != 0 then
        err s!"emacsclient failed: {out.stderr.trimAscii}"; return 1
      spawned := spawned.push ((← IO.monoNanosNow) - t0)
    IO.println s!"emacsclient, a process each: {m} requests: {stats spawned}"
    let med (xs : Array Nat) := (xs.qsort (· < ·))[xs.size / 2]!
    IO.println s!"the socket answers {med spawned / max 1 (med times)} times faster (medians)"
  return 0

def runDoctor (p : Parsed) : IO UInt32 := do
  let c ← colour
  let mut bad := 0
  let say (ok : Bool) (what : String) : IO Unit :=
    IO.println s!"{if ok then paint c "32" "✓" else paint c "31" "✗"} {what}"
  let dir ← socketDir
  let path ← socketPath p
  let dirOk ← dir.pathExists
  say dirOk s!"Emacs's server directory {dir}"
  if !dirOk then bad := bad + 1
  match ← Client.connect path with
  | .error e =>
    say false e.describe; bad := bad + 1
  | .ok conn =>
    say true s!"Emacs listens on {path}"
    match ← conn.request "server/discover" with
    | .ok (j, conn) =>
      let versions := ((j.getObjValD "result").getObjValAs? (Array String) "supportedVersions").toOption.getD #[]
      let modern := versions.contains Client.protocol
      say modern s!"Emacs speaks MCP {Client.protocol}{if modern then "" else " (it doesn't: update familiar)"}"
      if !modern then bad := bad + 1
      match ← conn.request "tools/list" with
      | .ok (j, _) =>
        let tools := ((j.getObjValD "result").getObjValAs? (Array Json) "tools").toOption.getD #[]
        say (!tools.isEmpty) s!"{tools.size} tools offered"
      | .error e => say false e.describe; bad := bad + 1
    | .error e => say false e.describe; bad := bad + 1
    Client.close conn
  let cache ← cacheFile path
  say true s!"cache {cache}{if ← cache.pathExists then "" else " (none yet: written on the first connection)"}"
  match ← (try some <$> IO.Process.output { cmd := "claude", args := #["mcp", "get", p.flag! "name" |>.as! String] } catch _ => pure none) with
  | none => say false "claude not found on PATH (familiar-mcp setup claude registers the bridge)"; bad := bad + 1
  | some out =>
    -- the Command line, not the arguments: the old registration passes --init-function=familiar-mcp-start
    let command := ((out.stdout.splitOn "\n").find? (fun l => l.trimAscii.toString.startsWith "Command:")).getD ""
    let uses := (command.splitOn "/").getLast?.any (fun w => w.trimAscii.toString == "familiar-mcp") || command.trimAscii.toString == "Command: familiar-mcp"
    say uses (if uses then s!"Claude Code starts the bridge as server {p.flag! "name" |>.as! String}"
              else s!"Claude Code's server {p.flag! "name" |>.as! String} isn't the bridge: familiar-mcp setup claude")
    if !uses then bad := bad + 1
  return if bad == 0 then 0 else 1

/-- The bridge as Claude Code should start it: by name when it is on PATH, so a rebuild doesn't
break the registration. -/
def selfCommand : IO String := do
  let path := (← IO.getEnv "PATH").getD ""
  for d in path.splitOn ":" do
    if d != "" && (← (System.FilePath.mk d / "familiar-mcp").pathExists) then return "familiar-mcp"
  return (← IO.appPath).toString

def runSetupClaude (p : Parsed) : IO UInt32 := do
  let scope := (p.flag! "scope" |>.as! Scope).name
  let name := p.flag! "name" |>.as! String
  let server ← serverName p
  let self ← selfCommand
  let extra := if server == "server" then #[] else #["--server", server]
  let remove := #["mcp", "remove", "-s", scope, name]
  let add := #["mcp", "add", "-s", scope, name, "--", self, "serve"] ++ extra
  let shown (args : Array String) := "claude " ++ " ".intercalate (args.toList.map fun a =>
    if a.toList.any (fun ch => ch.isWhitespace || "'\"$`\\".contains ch) then s!"'{a.replace "'" "'\\''"}'" else a)
  if p.hasFlag "dry-run" then
    IO.println (shown remove); IO.println (shown add); return 0
  -- argument vectors, no shell: nothing to quote
  let _ ← IO.Process.output { cmd := "claude", args := remove }
  let out ← IO.Process.output { cmd := "claude", args := add }
  if out.exitCode != 0 then
    err s!"{shown add}: {out.stderr.trimAscii}"; return 1
  IO.println s!"Claude Code starts {self} serve as MCP server {name} ({scope} scope); new sessions use it"
  return 0

/-- The sections outside the command tree, in `--help` and the manual. -/
def sections : List Docs.Section := [
  { title := "environment", body := [
      "XDG_RUNTIME_DIR\tWhere Emacs's server directory is ($XDG_RUNTIME_DIR/emacs), as for emacsclient.",
      "FAMILIAR_MCP_SERVER\tThe Emacs server's name when --server is not given (default: server).",
      "XDG_CACHE_HOME\tWhere the cache of Emacs's tools is kept (default ~/.cache).",
      "NO_COLOR\tSet: no colours, even on a terminal."] },
  { title := "files", body := [
      "$XDG_RUNTIME_DIR/emacs/NAME.mcp\tThe socket Emacs listens on (familiar-mcp-socket-mode), beside emacsclient's NAME.",
      "~/.cache/familiar-mcp/NAME.json\tEmacs's last server/discover and tools, for agents started while Emacs is away."] },
  { title := "exit status", body := [
      "0\tDone.",
      "1\tEmacs isn't reachable, or the tool failed (its message on stderr).",
      "2\tA usage error, or Emacs refused the request."] },
  { title := "examples", body := [
      "familiar-mcp setup claude\tRegister the bridge with Claude Code (user scope, server name emacs).",
      "familiar-mcp status\tIs Emacs listening, what does it offer, how fast does it answer?",
      "familiar-mcp call outline file=/etc/nixos/flake.nix\tCall a tool; KEY=VALUE typed by its schema.",
      "familiar-mcp eval '(buffer-name)'\tEvaluate Emacs Lisp (eval in familiar-mcp-powers).",
      "familiar-mcp bench --compare\tThe socket against an emacsclient per request.",
      "eval \"$(familiar-mcp completion zsh)\"\tCompletion, tool names asked of Emacs as you type."] }]

/-- The command tree, for the commands that print it.  `main` sets it: the tree names their
handlers, so they can't name the tree. -/
initialize rootCmd : IO.Ref (Option Cmd) ← IO.mkRef none

def runCompletion (p : Parsed) : IO UInt32 := do
  let some root ← rootCmd.get | return 1
  IO.print <| match p.positionalArg! "SHELL" |>.as! Shell with
    | .bash => Docs.bash root
    | .zsh => Docs.zsh root
    | .fish => Docs.fish root
  return 0

def runMan (_ : Parsed) : IO UInt32 := do
  let some root ← rootCmd.get | return 1
  IO.print (Docs.man root "" sections)
  return 0

def serveCmd : Cmd := `[Cli|
  serve VIA runServe;
  "Be an agent's MCP server (stdio): pass its messages to Emacs's socket and back. \
   While Emacs is away the agent still starts, from a cache of Emacs's tools; when Emacs comes \
   back (inotify sees the socket) the bridge connects again by itself."
  FLAGS:
    wait : Nat; "Seconds the first requests wait for Emacs when there is no cache."
    "no-cache"; "Neither read nor write the cache of Emacs's tools."
    force; "Run even when stdin is a terminal."
  EXTENSIONS:
    defaultValues! #[("wait", "3")]
]

def statusCmd : Cmd := `[Cli|
  status VIA runStatus;
  "Whether Emacs listens, what it offers (server, protocol versions, tools) and how fast it answers."
  FLAGS:
    json; "Print it as JSON."
]

def toolsCmd : Cmd := `[Cli|
  tools VIA runTools;
  "The tools Emacs offers now; with TOOL, its parameters."
  FLAGS:
    json; "Print the tools as MCP describes them (JSON)."
    names; "Print their names only, one a line (for completion)."
  ARGS:
    ...TOOL : String; "A tool to describe."
]

def callCmd : Cmd := `[Cli|
  call VIA runCall;
  "Call one of Emacs's tools and print its result. Each KEY=VALUE is typed by the tool's schema \
   (integers, numbers, booleans, strings)."
  FLAGS:
    json : String; "The arguments as a JSON object (KEY=VALUE pairs override)."
    timeout : Nat; "Seconds to wait for the answer."
  ARGS:
    TOOL : String; "The tool."
    ...ARGS : String; "Its arguments, KEY=VALUE."
  EXTENSIONS:
    defaultValues! #[("timeout", "60")]
]

def evalCmd : Cmd := `[Cli|
  eval VIA runEval;
  "Evaluate Emacs Lisp in Emacs (the eval_elisp tool) and print the value. The words are joined \
   with spaces; - reads the code from stdin."
  FLAGS:
    timeout : Nat; "Seconds to wait for the answer."
  ARGS:
    ...CODE : String; "Emacs Lisp."
  EXTENSIONS:
    defaultValues! #[("timeout", "60")]
]

def benchCmd : Cmd := `[Cli|
  bench VIA runBench;
  "Time requests over the socket (server/discover, one connection); with --compare, against \
   starting an emacsclient for each."
  FLAGS:
    n, count : Nat; "How many requests."
    compare; "Also time emacsclient -e nil."
  EXTENSIONS:
    defaultValues! #[("count", "200")]
]

def doctorCmd : Cmd := `[Cli|
  doctor VIA runDoctor;
  "Check every link: Emacs's server directory, the socket, the protocol, the tools, the cache, \
   and whether Claude Code starts the bridge."
  FLAGS:
    name : String; "The name of Claude Code's MCP server to check."
  EXTENSIONS:
    defaultValues! #[("name", "emacs")]
]

def setupClaudeCmd : Cmd := `[Cli|
  claude VIA runSetupClaude;
  "Register the bridge as one of Claude Code's MCP servers (claude mcp add), replacing one of \
   the same name."
  FLAGS:
    scope : Scope; "The configuration it goes in."
    name : String; "The server's name; its tools are mcp__NAME__TOOL."
    "dry-run"; "Print the claude commands instead of running them."
  EXTENSIONS:
    defaultValues! #[("scope", "user"), ("name", "emacs")]
]

def setupCmd : Cmd := `[Cli|
  setup NOOP;
  "Register the bridge with an agent."
  SUBCOMMANDS:
    setupClaudeCmd
]

def completionCmd : Cmd := `[Cli|
  completion VIA runCompletion;
  "Print the completion script for SHELL: eval \"$(familiar-mcp completion zsh)\"."
  ARGS:
    SHELL : Shell; "bash, zsh or fish."
]

def manCmd : Cmd := `[Cli|
  man VIA runMan;
  "Print the manual page (roff): familiar-mcp man | man -l -"
]

/-- The command tree. -/
def familiarMcp : Cmd := `[Cli|
  "familiar-mcp" NOOP; [FamiliarMcp.version]
  "The bridge between an agent and Emacs: an MCP server on stdio for the agent, a Unix socket to \
   Emacs (familiar-mcp-socket-mode), one connection per session. And commands to look at Emacs's \
   side from a shell."
  FLAGS:
    s, server : String; "The Emacs server's name, as emacsclient -s (default: $FAMILIAR_MCP_SERVER, else server)."
    socket : String; "The socket's path, instead of NAME.mcp in Emacs's server directory."
    v, verbose; "Report on stderr what goes where."
  SUBCOMMANDS:
    serveCmd; statusCmd; toolsCmd; callCmd; evalCmd; benchCmd; doctorCmd; setupCmd; completionCmd; manCmd
  EXTENSIONS:
    Docs.inheritFlags #[
      { longName := "server", shortName? := some "s", description := "The Emacs server's name, as emacsclient -s.", type := String },
      { longName := "socket", description := "The socket's path, instead of NAME.mcp in Emacs's server directory.", type := String },
      { longName := "verbose", shortName? := some "v", description := "Report on stderr what goes where.", type := Unit }];
    Docs.sectionsExtension sections;
    helpSubCommand
]


/-! ## Global flags before the subcommand

`familiar-mcp -s work status` as well as `familiar-mcp status -s work`, as git has it.  Cli reads
a command's flags after its path only, so the global flags in front move behind the path. -/

/-- The leading global flags (with their values) and what follows them. -/
partial def leadingGlobals (acc : Array String) : List String → Array String × List String
  | a :: rest =>
    if a ∈ ["-v", "--verbose"] || a.startsWith "--server=" || a.startsWith "--socket=" then
      leadingGlobals (acc.push a) rest
    else if a ∈ ["-s", "--server", "--socket"] then
      match rest with
      | v :: rest => leadingGlobals ((acc.push a).push v) rest
      | [] => (acc.push a, [])
    else (acc, a :: rest)
  | [] => (acc, [])

/-- The subcommand names at the front of `args`, and the rest. -/
partial def commandPath (c : Cmd) : List String → List String × List String
  | a :: rest =>
    match c.subCmd? a with
    | some s => let (p, r) := commandPath s rest; (a :: p, r)
    | none => ([], a :: rest)
  | [] => ([], [])

def hoistGlobals (root : Cmd) (args : List String) : List String :=
  let (globals, rest) := leadingGlobals #[] args
  if globals.isEmpty then args else
  let (path, rest) := commandPath root rest
  path ++ globals.toList ++ rest

/-- Parse and run; a usage error exits 2 (Cli's own `validate` says 1). -/
def main (args : List String) : IO UInt32 := do
  rootCmd.set (some familiarMcp)
  match familiarMcp.process (hoistGlobals familiarMcp args) with
  | .ok (cmd, parsed) =>
    if parsed.hasFlag "help" then parsed.printHelp; return 0
    if parsed.cmd.meta.hasVersion && parsed.hasFlag "version" then parsed.printVersion!; return 0
    if !parsed.cmd.subCmds.isEmpty then
      parsed.printHelp; return 0
    cmd.run parsed
  | .error (cmd, e) =>
    cmd.printError e
    return 2
