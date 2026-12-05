import FamiliarMcp.Json.Parser
import FamiliarMcp.Json.Printer
import FamiliarMcp.Json.FromToJson
import FamiliarMcp

/-! Tests of what the proofs don't state: framing on real byte streams, and the bridge's
decisions for whole sessions (Emacs away, back, gone mid-call, its tools changing).
`lake exe tests`; exit status 1 when one fails. -/
open Lean FamiliarMcp Frame Message Bridge

structure Outcome where
  failed : Nat := 0
  passed : Nat := 0

abbrev T := StateT Outcome IO

def check (name : String) (ok : Bool) (detail : String := "") : T Unit := do
  if ok then modify fun o => { o with passed := o.passed + 1 }
  else
    IO.eprintln s!"FAIL {name}{if detail.isEmpty then "" else s!": {detail}"}"
    modify fun o => { o with failed := o.failed + 1 }

def bytes (s : String) : ByteArray := s.toUTF8
def text (b : ByteArray) : String := String.fromUTF8! b

/-! ## Framing -/

def framing : T Unit := do
  -- one chunk, several lines, a partial one kept
  let (ls, f) := ({} : Framer).push (bytes "a\nbc\nde")
  check "lines of one chunk" (ls.map text == #["a", "bc"])
  check "partial line kept" (f.size == 2)
  let (ls, f) := f.push (bytes "f\n")
  check "partial line completed" (ls.map text == #["def"] && f.size == 0)
  -- byte by byte, a multibyte character split
  let msg := "{\"x\":\"Grüße 😀\"}\n{\"y\":1}\n"
  let mut f : Framer := {}
  let mut got : Array String := #[]
  for b in (bytes msg).toList do
    let (ls, f') := f.push (ByteArray.mk #[b])
    f := f'
    got := got ++ ls.map text
  check "byte by byte" (got == #["{\"x\":\"Grüße 😀\"}", "{\"y\":1}"]) s!"{got}"
  -- empty lines come through (and are skipped by the caller)
  let (ls, _) := ({} : Framer).push (bytes "\n\nz\n")
  check "empty lines" (ls.map text == #["", "", "z"])
  -- a big message in big chunks: the scan starts where it stopped (linear)
  let big := String.ofList (List.replicate 3000000 'a')
  let mut g : Framer := {}
  let mut n := 0
  let chunk := bytes (big.take 65536).toString
  for _ in [0:46] do
    let (ls, g') := g.push chunk; g := g'; n := n + ls.size
  let (ls, g') := g.push (bytes "\n")
  check "big message" (n == 0 && ls.size == 1 && ls[0]!.size == 46 * 65536 && g'.size == 0)

/-! ## The bridge -/

def mp : Json := Json.mkObj [
  ("io.modelcontextprotocol/protocolVersion", "2026-07-28"),
  ("io.modelcontextprotocol/clientCapabilities", Json.mkObj []),
  ("io.modelcontextprotocol/clientInfo", Json.mkObj [("name", "t"), ("version", "1")])]

def req (id : Json) (method : String) (extra : List (String × Json) := []) : Json :=
  Message.request id method (Json.mkObj (extra ++ [("_meta", mp)]))

def legacy (id : Json) (method : String) (params : Json := Json.mkObj []) : Json :=
  Message.request id method params

def toolsJson (names : List String) : Json :=
  Json.arr (names.toArray.map fun n => Json.mkObj [("name", toJson n)])

def cache : Cache := ⟨Json.mkObj [("supportedVersions", toJson #["2026-07-28"])], toolsJson ["outline"]⟩

def run (s : State) (es : List Event) : State × List Action :=
  es.foldl (fun (s, acc) e => let (s, a) := step s e; (s, acc ++ a)) (s, [])

def replies (acts : List Action) : List (Json × Json) :=
  acts.filterMap fun | .reply id m => some (id, m) | _ => none
def forwards (acts : List Action) : List Json :=
  acts.filterMap fun | .forward m => some m | _ => none
def toEmacs (acts : List Action) : List Json :=
  acts.filterMap fun | .toEmacs m => some m | _ => none
def notifies (acts : List Action) : List Json :=
  acts.filterMap fun | .notify m => some m | _ => none
def method (j : Json) : String := (j.getObjValAs? String "method").toOption.getD ""
def errCode (m : Json) : Option Int := ((m.getObjValD "error").getObjValAs? Int "code").toOption
def isToolError (m : Json) : Bool := ((m.getObjValD "result").getObjValAs? Bool "isError").toOption == some true

def offlineSession : T Unit := do
  let s : State := { cache, socket := "/run/user/1000/emacs/server.mcp" }
  let (_, a) := run s [.client (req 1 "server/discover"), .client (req 2 "tools/list"),
    .client (req 3 "tools/call" [("name", "outline"), ("arguments", Json.mkObj [])])]
  let r := replies a
  check "offline: every request answered" (r.map (·.1) == [1, 2, 3])
  check "offline: tools from the cache"
    (((r[1]!.2.getObjValD "result").getObjValD "tools") == toolsJson ["outline"])
  check "offline: a call is a tool error, not a protocol error" (isToolError r[2]!.2)
  check "offline: nothing for Emacs" (toEmacs a).isEmpty
  -- no cache: discover fails with the bridge's own code
  let (_, a) := run { socket := "x" } [.client (req 1 "server/discover")]
  check "offline without cache: error -31000"
    (errCode (replies a)[0]!.2 == some emacsUnavailable)
  -- legacy client offline: initialize and ping answered from the cache
  let (_, a) := run s [.client (legacy 1 "initialize" (Json.mkObj [("protocolVersion", "2025-06-18")])),
    .client (Message.notification "notifications/initialized"), .client (legacy 2 "ping")]
  check "offline legacy: initialize and ping" ((replies a).map (·.1) == [1, 2])

def hello : Json := Json.mkObj [("client", "claude")]

def connectSession : T Unit := do
  -- a legacy agent initialised and subscribed offline; Emacs arrives
  let s : State := { cache }
  let (s, _) := run s [.client (legacy 1 "initialize" (Json.mkObj [("protocolVersion", "2025-06-18")])),
    .client (Message.notification "notifications/initialized")]
  let (s, a) := step s (.connected hello)
  let sent := (toEmacs a).map method
  check "connect: hello first" (sent.head? == some "$/familiar/hello") s!"{sent}"
  check "connect: the agent's initialize replayed" (sent.contains "initialize" && sent.contains "notifications/initialized")
  check "connect: own discover and tools" (sent.contains "server/discover" && sent.contains "tools/list")
  check "connect: nothing told the agent" (replies a).isEmpty
  -- the replayed initialize's answer stays in the bridge
  let initId := ((toEmacs a).find? (fun m => method m == "initialize")).get!.getObjValD "id"
  let (s, a) := step s (.emacs (Message.result initId (Json.mkObj [])))
  check "connect: replayed answer kept" (forwards a).isEmpty
  -- a call now goes to Emacs, and its answer to the agent
  let (s, a) := step s (.client (legacy 5 "tools/call" (Json.mkObj [("name", "outline")])))
  check "online: call forwarded" ((toEmacs a).map method == ["tools/call"])
  let (s, a) := step s (.emacs (Message.result 5 (Json.mkObj [("content", Json.arr #[])])))
  check "online: answer to the agent" ((forwards a).length == 1)
  -- Emacs goes away mid-call: the call is answered
  let (s, _) := step s (.client (legacy 6 "tools/call" (Json.mkObj [("name", "outline")])))
  let (_, a) := step s .disconnected
  check "gone mid-call: answered" ((replies a).map (·.1) == [6])
  check "gone mid-call: as a tool error" (isToolError (replies a)[0]!.2)

def toolsChangeSession : T Unit := do
  let s : State := { cache }
  let (s, _) := run s [.client (req "l" "subscriptions/listen"
      [("notifications", Json.mkObj [("toolsListChanged", true)])]),
    .client (req 2 "tools/list")]
  let (s, a) := step s (.connected hello)
  let own (what : String) := ((toEmacs a).find? (fun m => method m == what)).get!.getObjValD "id"
  let ack := ((toEmacs a).find? (fun m => method m == "subscriptions/listen")).get!
  -- Emacs acknowledges the replayed subscription: not the agent's business
  let (s, a2) := step s (.emacs (Message.notification "notifications/subscriptions/acknowledged"
    (some (Json.mkObj [("_meta", Json.mkObj [("io.modelcontextprotocol/subscriptionId", ack.getObjValD "id")])]))))
  check "replayed ack swallowed" (forwards a2).isEmpty
  let (s, a3) := step s (.emacs (Message.result (own "server/discover") (Json.mkObj [("supportedVersions", toJson #["2026-07-28"])])))
  check "discover alone saves nothing yet" (a3.all fun | .saveCache _ => false | _ => true)
  let (_, a4) := step s (.emacs (Message.result (own "tools/list") (Json.mkObj [("tools", toolsJson ["outline", "eval_elisp"])])))
  check "both known: cache saved" (a4.any fun | .saveCache c => c.tools == toolsJson ["outline", "eval_elisp"] | _ => false)
  check "new tools: the subscriber told"
    ((notifies a4 ++ forwards a4).any (fun m => method m == "notifications/tools/list_changed"))

def badInput : T Unit := do
  let (_, a) := step {} (.client (Json.mkObj [("jsonrpc", "2.0"), ("id", 1)]))
  check "invalid request answered -32600"
    (errCode (replies a)[0]!.2 == some (-32600))

/-! ## Naming the agent -/

def naming : T Unit := do
  let n := Run.programName
  check "argv0 path" (n "/nix/store/x-claude-code-2.1/bin/claude" == "claude")
  check "nix wrapper" (n "/nix/store/x/bin/.claude-wrapped" == "claude")
  check "nix unwrapped" (n ".claude-unwrapped" == "claude")
  check "plain comm" (n "codex\n" == "codex")
  check "nothing" (n "" == "?")
  let cmdline := String.ofList ("agent-demo".toList ++ [Char.ofNat 0] ++ "-c".toList ++ [Char.ofNat 0] ++ "sleep 9 | /x/familiar-mcp serve".toList ++ [Char.ofNat 0])
  check "first argument of a cmdline" (Run.firstArg cmdline == "agent-demo")
  check "named by it" (n (Run.firstArg cmdline) == "agent-demo")

def main : IO UInt32 := do
  let ((), o) ← (do framing; offlineSession; connectSession; toolsChangeSession; badInput; naming).run {}
  IO.println s!"{o.passed} passed, {o.failed} failed"
  return if o.failed == 0 then 0 else 1
