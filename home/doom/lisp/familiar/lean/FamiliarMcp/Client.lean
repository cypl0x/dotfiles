import FamiliarMcp.Json.Parser
import FamiliarMcp.Json.Printer
import FamiliarMcp.Json.FromToJson
import FamiliarMcp.Sys
import FamiliarMcp.Frame
import FamiliarMcp.Message

/-! A client of Emacs's socket for the commands a person types (`status`, `tools`, `call`, `eval`,
`bench`, `doctor`): one connection, modern requests (no handshake), each answer awaited. -/
namespace FamiliarMcp.Client
open Lean Sys Frame Message

/-- The protocol version the commands speak. -/
def protocol : String := "2026-07-28"

/-- An open connection to Emacs. -/
structure Conn where
  fd : Fd
  framer : Framer := {}
  /-- Lines received, not yet asked for. -/
  backlog : Array Json := #[]
  next : Nat := 1

/-- Why a command could not talk to Emacs. -/
inductive Failure where
  | noSocket (path : System.FilePath)
  | refused (path : System.FilePath)
  | timeout (method : String) (ms : Nat)
  | closed
  | other (msg : String)

def Failure.describe : Failure → String
  | .noSocket p => s!"no socket at {p}: Emacs isn't running, or familiar-mcp-socket-mode is off (M-x familiar-mcp-socket-mode)"
  | .refused p => s!"nothing listens on {p}: Emacs left it behind; start Emacs again (or turn familiar-mcp-socket-mode on)"
  | .timeout m ms => s!"Emacs didn't answer {m} within {ms} ms (busy? a question in the minibuffer?)"
  | .closed => "Emacs closed the connection"
  | .other m => m

/-- Connect to the socket at `path`. -/
def connect (path : System.FilePath) : IO (Except Failure Conn) := do
  init
  try return .ok { fd := ← connectUnix path }
  catch
    | .noFileOrDirectory .. => return .error (.noSocket path)
    | .noSuchThing .. => return .error (.refused path)
    | e => return .error (.other s!"{path}: {e}")

def close (c : Conn) : IO Unit := Sys.close c.fd

/-- The params of a modern request: `extra` and the version metadata. -/
def withMeta (extra : List (String × Json)) : Json :=
  Json.mkObj (extra ++ [("_meta", bridgeMeta protocol)])

/-- Read until a line arrives or `deadline` (monotonic ms) passes. -/
partial def Conn.receive (c : Conn) (deadline : UInt64) : IO (Except Failure (Json × Conn)) := do
  if h : 0 < c.backlog.size then
    return .ok (c.backlog[0], { c with backlog := c.backlog.extract 1 c.backlog.size })
  let now ← nowMs
  if now ≥ deadline then return .error (.timeout "" 0)
  let (r, _, _, _) ← poll ⟨c.fd, pollIn⟩ {} {} {} (some (deadline - now).toNat)
  if !r.readable then return .error (.timeout "" 0)
  match ← (try read c.fd catch _ => pure .eof) with
  | .eof => return .error .closed
  | .nothingYet => c.receive deadline
  | .bytes b =>
    let (lines, f) := c.framer.push b
    let parsed := lines.filterMap fun l => (parse l).toOption
    Conn.receive { c with framer := f, backlog := c.backlog ++ parsed } deadline

/-- Send a request and wait for its answer (other lines are skipped). -/
partial def Conn.request (c : Conn) (method : String) (extra : List (String × Json) := [])
    (timeoutMs : Nat := 10000) : IO (Except Failure (Json × Conn)) := do
  let id := toJson c.next
  writeAll c.fd (render (Message.request id method (withMeta extra)))
  let deadline := (← nowMs) + timeoutMs.toUInt64
  let rec wait (c : Conn) : IO (Except Failure (Json × Conn)) := do
    match ← c.receive deadline with
    | .error (.timeout _ _) => return .error (.timeout method timeoutMs)
    | .error e => return .error e
    | .ok (j, c) =>
      if (j.getObjVal? "id").toOption == some id then return .ok (j, c) else wait c
  wait { c with next := c.next + 1 }

/-- A tool's result text (its text content items, joined) and whether it is an error. -/
def toolText (result : Json) : String × Bool :=
  let items := match result.getObjValAs? (Array Json) "content" with
    | .ok xs => xs
    | .error _ => #[]
  let texts := items.filterMap fun i => (i.getObjValAs? String "text").toOption
  let isError := match result.getObjValAs? Bool "isError" with
    | .ok b => b
    | .error _ => false
  ("\n".intercalate texts.toList, isError)

end FamiliarMcp.Client
