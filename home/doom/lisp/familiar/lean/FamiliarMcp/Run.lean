import FamiliarMcp.Json.Parser
import FamiliarMcp.Json.Printer
import FamiliarMcp.Json.FromToJson
import FamiliarMcp.Sys
import FamiliarMcp.Frame
import FamiliarMcp.Message
import FamiliarMcp.Bridge
import FamiliarMcp.Version

/-! `familiar-mcp serve`: the bridge's I/O around `Bridge.step`.  One thread, one poll(2) over the
agent's stdin, Emacs's socket, stdout when there is something to write and an inotify watch on the
socket's directory; every descriptor non-blocking, each direction its own queue, so neither side
waits for the other: an agent that stops reading doesn't stall Emacs, an Emacs busy for a while
doesn't stall the agent's other requests.

Emacs away, the bridge tries again after 0.1 s, doubling to 5 s, and at once when the socket appears
in its directory (inotify).  The first requests of a session wait up to `--wait` for Emacs when
there is no cache to answer them from. -/
namespace FamiliarMcp.Run
open Lean Sys Frame Message Bridge

/-- How the bridge runs. -/
structure Config where
  socket : System.FilePath
  /-- Where Emacs's last discover result and tools are kept. -/
  cacheFile : Option System.FilePath
  /-- How long the first requests wait for Emacs when there is no cache, in ms. -/
  waitMs : Nat := 3000
  verbose : Bool := false
  /-- Bytes one message may have. -/
  maxLine : Nat := 64 * 1024 * 1024

/-- Bytes waiting to be written to one descriptor. -/
structure Queue where
  items : Array ByteArray := #[]
  /-- Bytes of the first item already written. -/
  off : Nat := 0

def Queue.isEmpty (q : Queue) : Bool := q.items.isEmpty
def Queue.push (q : Queue) (b : ByteArray) : Queue := { q with items := q.items.push b }

/-- Write what the descriptor takes now; `none` when it is gone. -/
partial def Queue.flush (q : Queue) (fd : Fd) : IO (Option Queue) := do
  if h : 0 < q.items.size then
    let item := q.items[0]
    let n ← try write fd item q.off catch _ => return none
    if q.off + n ≥ item.size then
      Queue.flush { items := q.items.extract 1 q.items.size, off := 0 } fd
    else if n == 0 then return some q
    else return some { q with off := q.off + n }
  else return some q

/-- The loop's memory. -/
structure Loop where
  bridge : Bridge.State
  emacs : Fd := .none
  fromClient : Framer := {}
  fromEmacs : Framer := {}
  toClient : Queue := {}
  toEmacs : Queue := {}
  stdinOpen : Bool := true
  retryAt : UInt64 := 0
  backoff : Nat := 100
  watch : Fd := .none
  /-- The agent's first lines, waiting for Emacs (no cache to answer them from). -/
  held : Array Json := #[]
  graceUntil : UInt64 := 0

def log (msg : String) : IO Unit := do
  let e ← IO.getStderr
  e.putStrLn s!"familiar-mcp: {msg}"
  e.flush

/-- A program's name as a person knows it, from its argv[0] (or /proc's 15-character comm): the
file name without Nix's wrapper decorations, so `.claude-wrapped` is claude. -/
def programName (raw : String) : String :=
  let base := ((raw.splitOn "/").getLast?.getD raw).trimAscii.toString
  let base := if base.startsWith "." then String.ofList (base.toList.drop 1) else base
  let strip (s suffix : String) := if s.endsWith suffix then String.ofList (s.toList.take (s.length - suffix.length)) else s
  let base := strip (strip base "-unwrapped") "-wrapped"
  if base.isEmpty then "?" else base

/-- The first of NUL-separated arguments, as /proc/PID/cmdline has them. -/
def firstArg (cmdline : String) : String := String.ofList (cmdline.toList.takeWhile (· != (Char.ofNat 0)))

/-- The agent: its program's name and process id, the directory it works in. -/
def hello : IO Json := do
  let ppid ← getppid
  let argv0 ← try (return firstArg (← IO.FS.readFile s!"/proc/{ppid}/cmdline"))
    catch _ => pure ""
  let comm ← try (return (← IO.FS.readFile s!"/proc/{ppid}/comm").trimAscii.toString) catch _ => pure "?"
  let cwd ← try (return (← IO.currentDir).toString) catch _ => pure ""
  return Json.mkObj [("client", toJson (programName (if argv0.isEmpty then comm else argv0))),
    ("pid", toJson ppid.toNat), ("cwd", toJson cwd),
    ("bridge", toJson FamiliarMcp.version), ("bridgePid", toJson (← IO.Process.getPID).toNat)]

def loadCache (file : Option System.FilePath) : IO (Option Cache) := do
  let some f := file | return none
  try
    let j ← IO.ofExcept (Json.parse (← IO.FS.readFile f))
    return some ⟨j.getObjValD "discover", j.getObjValD "tools"⟩
  catch _ => return none

/-- Write the cache, atomically (a rename), quietly on failure: a cache is a convenience. -/
def saveCache (file : Option System.FilePath) (c : Cache) : IO Unit := do
  let some f := file | return
  try
    if let some dir := f.parent then IO.FS.createDirAll dir
    let tmp := f.toString ++ s!".{(← IO.Process.getPID)}.tmp"
    IO.FS.writeFile tmp (Json.mkObj [("discover", c.discover), ("tools", c.tools)]).compress
    IO.FS.rename tmp f
  catch _ => pure ()

/-- Carry out what the bridge decided. -/
def act (cfg : Config) (l : Loop) (acts : List Action) : IO Loop := do
  let mut l := l
  for a in acts do
    match a with
    | .reply _ m | .forward m | .notify m =>
      if cfg.verbose then log s!"→ agent {m.compress.take 300}"
      l := { l with toClient := l.toClient.push (render m) }
    | .toEmacs m =>
      if cfg.verbose then log s!"→ emacs {m.compress.take 300}"
      if !l.emacs.isNone then l := { l with toEmacs := l.toEmacs.push (render m) }
    | .saveCache c => saveCache cfg.cacheFile c
    | .log t => log t
  return l

def stepWith (cfg : Config) (l : Loop) (e : Event) : IO Loop := do
  let (b, acts) := step l.bridge e
  act cfg { l with bridge := b } acts

/-- Emacs went away (or never answered): forget the connection, answer what it left open. -/
def drop (cfg : Config) (l : Loop) (why : String) : IO Loop := do
  close l.emacs
  log s!"Emacs went away ({why}); connecting again when it is back"
  let l := { l with emacs := .none, fromEmacs := {}, toEmacs := {}, backoff := 100 }
  let l ← stepWith cfg l .disconnected
  return { l with retryAt := (← nowMs) + 100 }

/-- Try to reach Emacs. -/
def tryConnect (cfg : Config) (l : Loop) : IO Loop := do
  try
    let fd ← connectUnix cfg.socket
    log s!"connected to Emacs on {cfg.socket}"
    stepWith cfg { l with emacs := fd, backoff := 100 } (.connected (← hello))
  catch e =>
    if cfg.verbose then log s!"no Emacs on {cfg.socket}: {((toString e).splitOn "\n").head!}"
    let now ← nowMs
    return { l with retryAt := now + l.backoff.toUInt64, backoff := min (l.backoff * 2) 5000 }

/-- Whether the agent's lines must wait for Emacs: away, nothing cached, still in the grace time. -/
def mustHold (l : Loop) (now : UInt64) : Bool :=
  !l.bridge.online && l.bridge.cache.isNone && now < l.graceUntil

/-- Lines from the agent. -/
def clientLines (cfg : Config) (l : Loop) (lines : Array ByteArray) : IO Loop := do
  let mut l := l
  for line in lines do
    if line.isEmpty then continue
    match parse line with
    | .error e =>
      l := { l with toClient := l.toClient.push (render (error Json.null (-32700) s!"Parse error: {e}")) }
    | .ok j =>
      if cfg.verbose then log s!"← agent {j.compress.take 300}"
      if mustHold l (← nowMs) then l := { l with held := l.held.push j }
      else l ← stepWith cfg l (.client j)
  return l

/-- Lines from Emacs. -/
def emacsLines (cfg : Config) (l : Loop) (lines : Array ByteArray) : IO Loop := do
  let mut l := l
  for line in lines do
    if line.isEmpty then continue
    match parse line with
    | .error e => log s!"Emacs sent a line that is not JSON ({e}); ignored"
    | .ok j =>
      if cfg.verbose then log s!"← emacs {j.compress.take 300}"
      l ← stepWith cfg l (.emacs j)
  return l

/-- Release the held lines once they need not wait. -/
def release (cfg : Config) (l : Loop) : IO Loop := do
  if l.held.isEmpty || mustHold l (← nowMs) then return l
  let held := l.held
  let mut l := { l with held := #[] }
  for j in held do l ← stepWith cfg l (.client j)
  return l

partial def loop (cfg : Config) (l : Loop) : IO UInt32 := do
  let now ← nowMs
  let mut l := l
  if l.emacs.isNone && now ≥ l.retryAt then l ← tryConnect cfg l
  l ← release cfg l
  if !l.stdinOpen && l.toClient.isEmpty then
    close l.emacs
    return 0
  let now ← nowMs
  let timeout : Option Nat :=
    if l.emacs.isNone then
      let retry := if l.retryAt > now then (l.retryAt - now).toNat else 0
      let grace := if !l.held.isEmpty && l.graceUntil > now then (l.graceUntil - now).toNat else retry
      some (max 1 (min retry grace))
    else none
  let (rIn, rEmacs, rOut, rWatch) ← poll
    ⟨if l.stdinOpen then .stdin else .none, pollIn⟩
    ⟨l.emacs, pollIn ||| (if l.toEmacs.isEmpty then 0 else pollOut)⟩
    ⟨if l.toClient.isEmpty then .none else .stdout, pollOut⟩
    ⟨l.watch, pollIn⟩
    timeout
  -- The agent
  if rIn.readable then
    match ← (try read .stdin catch _ => pure .eof) with
    | .bytes b =>
      let (lines, f) := l.fromClient.push b
      l := { l with fromClient := f }
      if f.size > cfg.maxLine then
        log s!"a message from the agent is longer than {cfg.maxLine} bytes; dropped"
        l := { l with fromClient := {} }
      l ← clientLines cfg l lines
    | .nothingYet => pure ()
    | .eof =>
      if cfg.verbose then log "the agent closed its end; leaving"
      shutdownWrite l.emacs
      l := { l with stdinOpen := false }
  -- Emacs
  if !l.emacs.isNone && rEmacs.readable then
    match ← (try read l.emacs catch _ => pure .eof) with
    | .bytes b =>
      let (lines, f) := l.fromEmacs.push b
      l := { l with fromEmacs := f }
      l ← emacsLines cfg l lines
      if f.size > cfg.maxLine then l ← drop cfg l "a message longer than the limit"
    | .nothingYet => pure ()
    | .eof => l ← drop cfg l "its socket closed"
  if !l.emacs.isNone && !l.toEmacs.isEmpty && rEmacs.writable then
    match ← l.toEmacs.flush l.emacs with
    | some q => l := { l with toEmacs := q }
    | none => l ← drop cfg l "a write failed"
  if !l.toClient.isEmpty && rOut.writable then
    match ← l.toClient.flush .stdout with
    | some q => l := { l with toClient := q }
    | none => return 0                -- the agent is gone
  -- The socket appeared
  if rWatch.readable then
    if ← watchSaw l.watch (cfg.socket.fileName.getD "") then
      l := { l with retryAt := 0, backoff := 100 }
  loop cfg l

/-- Run the bridge until the agent closes its end. -/
def serve (cfg : Config) : IO UInt32 := do
  init
  setNonblocking .stdin
  setNonblocking .stdout
  let cache ← loadCache cfg.cacheFile
  let watch ← match cfg.socket.parent with
    | some dir => watchDir dir
    | none => pure .none
  let now ← nowMs
  loop cfg { bridge := { socket := cfg.socket.toString, cache }, watch,
             graceUntil := now + cfg.waitMs.toUInt64 }

end FamiliarMcp.Run
