import FamiliarMcp.Json.Parser
import FamiliarMcp.Json.Printer
import FamiliarMcp.Json.FromToJson
import FamiliarMcp.Message

/-! The bridge's decisions, apart from its system calls: a pure step from a state and an event (a
line from the agent, a line from Emacs, Emacs connecting or going away) to a new state and what to
send where.  `Run` does the I/O around it.

What the bridge does beyond passing lines both ways:

- **Emacs away.**  Requests are answered here, from a cache of Emacs's last `server/discover` and
  tools list: the agent's session starts while Emacs doesn't run, its tools listed; a tool call then
  says Emacs isn't there (a tool error the model can act on).  Without a cache, requests fail with
  `emacsUnavailable`.
- **Emacs back.**  What made the agent's session is replayed, its answers kept here: the legacy
  `initialize` (and `notifications/initialized`), each open `subscriptions/listen` (same id: the
  agent matches notifications by it).  Then the bridge asks for the tools itself, and if they differ
  from what the agent last got, tells it (`notifications/tools/list_changed`).
- **Emacs gone mid-call.**  Every request Emacs had not answered is answered here, once.

Proved below: going away answers each open request exactly once and leaves none open
(`disconnected_answers_each`); a request made while Emacs is away gets exactly one reply, except a
subscription, whose reply is its end (`offline_request_answered`); an answer to the bridge's own
request never reaches the agent (`own_answer_kept`). -/
namespace FamiliarMcp.Bridge
open Lean Message

/-- The code of the bridge's own errors (Emacs not there): outside JSON-RPC's reserved range, as
MCP asks of new codes. -/
def emacsUnavailable : Int := -31000

/-- Emacs's last answers, kept for when it is away. -/
structure Cache where
  /-- A `server/discover` result. -/
  discover : Json
  /-- A `tools/list` result's `tools`. -/
  tools : Json
  deriving Inhabited

/-- An agent's request Emacs has not answered yet. -/
structure Open where
  key : String
  id : Json
  method : String
  modern : Bool

/-- The bridge's memory. -/
structure State where
  online : Bool := false
  /-- The agent's requests Emacs has not answered. -/
  opens : List Open := []
  /-- Keys of the bridge's own requests: their answers stay here. -/
  own : List String := []
  ownTools : Option String := none
  ownDiscover : Option String := none
  /-- The agent's legacy `initialize`, replayed when Emacs comes back. -/
  legacyInit : Option Json := none
  legacyReady : Bool := false
  /-- The agent's open subscriptions. -/
  listens : List Json := []
  /-- Subscriptions just replayed: Emacs's acknowledgement of each stays here. -/
  quietAcks : List String := []
  /-- The tools the agent last got, as a hash of their JSON. -/
  toolsSeen : Option UInt64 := none
  cache : Option Cache := none
  /-- Emacs's latest discover and tools results this session: they arrive one by one, and the
  cache is written once both are known. -/
  fresh : Option Json × Option Json := (none, none)
  /-- For the bridge's own ids. -/
  next : Nat := 0
  /-- Where Emacs is expected, for messages. -/
  socket : String := ""

/-- What happens. -/
inductive Event where
  | client (j : Json)
  | emacs (j : Json)
  | connected (hello : Json)
  | disconnected

/-- What to do. -/
inductive Action where
  /-- Answer the agent's request `id` (the whole response). -/
  | reply (id : Json) (message : Json)
  /-- Pass on a message from Emacs. -/
  | forward (message : Json)
  /-- A notification the bridge makes. -/
  | notify (message : Json)
  | toEmacs (message : Json)
  | saveCache (c : Cache)
  | log (text : String)

/-- The newest legacy version, for a legacy `initialize` answered here. -/
def legacyDefault : String := "2025-11-25"

def offlineText (s : State) : String :=
  s!"Emacs isn't listening on {s.socket} (not running, or familiar-mcp-socket-mode is off). " ++
  "The bridge connects as soon as it is; call again then."

def goneText : String :=
  "Emacs went away during this call (it quit or restarted). The bridge connects again when it is back; call again then."

def hashTools (tools : Json) : UInt64 := hash tools.compress

/-- A result, with `resultType` for a modern request. -/
def complete (modern : Bool) (fields : List (String × Json)) : Json :=
  Json.mkObj (if modern then ("resultType", "complete") :: fields else fields)

/-- A tool call's failure as a tool result. -/
def toolError (modern : Bool) (text : String) : Json :=
  complete modern [("content", Json.arr #[Json.mkObj [("type", "text"), ("text", toJson text)]]),
                   ("isError", true)]

/-- The agent's request `id` answered with a result. -/
def replyResult (id : Json) (r : Json) : Action := .reply id (result id r)

/-- The agent's request `id` answered with an error. -/
def replyError (id : Json) (code : Int) (text : String) : Action := .reply id (error id code text)

/-- Whether a subscription asked for tools-list changes. -/
def wantsTools (listen : Json) : Bool :=
  match ((params listen).getObjValD "notifications").getObjValAs? Bool "toolsListChanged" with
  | .ok b => b
  | .error _ => false

/-- Tell the agent its tools changed, the way its era wants. -/
def toolsChanged (s : State) : List Action :=
  if s.legacyInit.isSome then
    if s.legacyReady then [.notify (notification "notifications/tools/list_changed")] else []
  else
    (s.listens.filter wantsTools).map fun l =>
      .notify (notification "notifications/tools/list_changed" (some (Json.mkObj
        [("_meta", Json.mkObj [("io.modelcontextprotocol/subscriptionId", l.getObjValD "id")])])))

/-- The legacy `initialize` result made from the cache. -/
def legacyInitResult (c : Cache) (asked : Option String) : Json :=
  let supported := match (c.discover.getObjValAs? (Array String) "supportedVersions") with
    | .ok vs => vs
    | .error _ => #[]
  let version := match asked with
    | some v => if supported.contains v && v < "2026" then v else legacyDefault
    | none => legacyDefault
  let info := (c.discover.getObjValD "_meta").getObjValD "io.modelcontextprotocol/serverInfo"
  let instr := match c.discover.getObjVal? "instructions" with
    | .ok i => [("instructions", i)]
    | .error _ => []
  Json.mkObj ([("protocolVersion", toJson version),
               ("capabilities", c.discover.getObjValD "capabilities"),
               ("serverInfo", info)] ++ instr)

/-- A request made while Emacs is away, answered here. -/
def offline (s : State) (j : Json) (id : Json) (method : String) : State × List Action :=
  let modern := (modernVersion? j).isSome
  match method with
  | "server/discover" =>
    match s.cache with
    | some c => (s, [replyResult id c.discover])
    | none => (s, [replyError id emacsUnavailable (offlineText s)])
  | "initialize" =>
    let s := { s with legacyInit := some j, legacyReady := false }
    match s.cache with
    | some c =>
      (s, [replyResult id (legacyInitResult c ((params j).getObjValAs? String "protocolVersion").toOption)])
    | none => (s, [replyError id emacsUnavailable (offlineText s)])
  | "tools/list" =>
    match s.cache with
    | some c => ({ s with toolsSeen := some (hashTools c.tools) },
                 [replyResult id (complete modern [("tools", c.tools)])])
    | none => (s, [replyError id emacsUnavailable (offlineText s)])
  | "ping" => (s, [replyResult id (Json.mkObj [])])
  | "tools/call" => (s, [replyResult id (toolError modern (offlineText s))])
  | _ => (s, [replyError id emacsUnavailable (offlineText s)])

/-- The agent's request while Emacs is there: remembered, passed on. -/
def online (s : State) (j : Json) (id : Json) (method : String) : State × List Action :=
  let s := match method with
    | "initialize" => { s with legacyInit := some j, legacyReady := false }
    | "subscriptions/listen" => { s with listens := s.listens ++ [j] }
    | _ => { s with opens := s.opens ++ [⟨key id, id, method, (modernVersion? j).isSome⟩] }
  (s, [.toEmacs j])

/-- The agent's subscription acknowledged here, Emacs being away; replayed when it comes back. -/
def listenOffline (s : State) (j : Json) (id : Json) : State × List Action :=
  let granted : List (String × Json) := if wantsTools j then [("toolsListChanged", true)] else []
  ({ s with listens := s.listens ++ [j] },
   [.notify (notification "notifications/subscriptions/acknowledged" (some (Json.mkObj
     [("_meta", Json.mkObj [("io.modelcontextprotocol/subscriptionId", id)]),
      ("notifications", Json.mkObj granted)])))])

/-- A line from the agent. -/
def fromClient (s : State) (j : Json) : State × List Action :=
  match classify j with
  | .request id method =>
    if method == "subscriptions/listen" && !s.online then listenOffline s j id
    else if s.online then online s j id method
    else offline s j id method
  | .notification method =>
    let s := match method with
      | "notifications/initialized" => { s with legacyReady := true }
      | "notifications/cancelled" =>
        let k := key ((params j).getObjValD "requestId")
        { s with opens := s.opens.filter (·.key != k),
                 listens := s.listens.filter (fun l => key (l.getObjValD "id") != k) }
      | _ => s
    (s, if s.online then [.toEmacs j] else [])
  | .response _ => (s, if s.online then [.toEmacs j] else [])
  | .invalid why => (s, [.reply Json.null (error Json.null (-32600) s!"Invalid Request: {why}")])

/-- The cache with a new discover or tools result, and the action saving it. -/
def recache (s : State) (discover tools : Option Json) : State × List Action :=
  let fresh := (discover.orElse fun _ => s.fresh.1, tools.orElse fun _ => s.fresh.2)
  let s := { s with fresh }
  match fresh with
  | (some d, some t) => let c : Cache := ⟨d, t⟩; ({ s with cache := some c }, [.saveCache c])
  | _ => (s, [])

/-- Whether `tools` differ from what the agent last got. -/
def toolsDiffer (s : State) (tools : Json) : Bool :=
  match s.toolsSeen with
  | some h => h != hashTools tools
  | none => false

/-- An answer to one of the bridge's own requests: kept here. -/
def ownAnswer (s : State) (k : String) (j : Json) : State × List Action :=
  let s := { s with own := s.own.erase k }
  let r := j.getObjValD "result"
  if s.ownTools == some k then
    let tools := r.getObjValD "tools"
    let rc := recache { s with ownTools := none } none (some tools)
    if toolsDiffer rc.1 tools then ({ rc.1 with toolsSeen := none }, rc.2 ++ toolsChanged rc.1)
    else rc
  else if s.ownDiscover == some k then
    recache { s with ownDiscover := none } (some r) none
  else (s, [])

/-- A line from Emacs. -/
def fromEmacs (s : State) (j : Json) : State × List Action :=
  match classify j with
  | .response id =>
    let k := key id
    if s.own.contains k then ownAnswer s k j
    else
      match s.opens.find? (·.key == k) with
      | some o =>
        let s := { s with opens := s.opens.filter (·.key != k) }
        let r := j.getObjValD "result"
        let (s, save) :=
          if o.method == "tools/list" && (j.getObjVal? "result").isOk then
            let tools := r.getObjValD "tools"
            recache { s with toolsSeen := some (hashTools tools) } none (some tools)
          else if o.method == "server/discover" && (j.getObjVal? "result").isOk then
            recache s (some r) none
          else (s, [])
        (s, .forward j :: save)
      | none =>
        let s := { s with listens := s.listens.filter (fun l => key (l.getObjValD "id") != k) }
        (s, [.forward j])
  | .notification "notifications/subscriptions/acknowledged" =>
    let k := key ((metaOf j).getObjValD "io.modelcontextprotocol/subscriptionId")
    if s.quietAcks.contains k then ({ s with quietAcks := s.quietAcks.erase k }, [])
    else (s, [.forward j])
  | _ => (s, [.forward j])

/-- An own request id. -/
def ownId (n : Nat) (what : String) : Json := toJson s!"familiar-mcp:{what}:{n}"

/-- Emacs connected: say who we are, replay what made the session, ask for the tools. -/
def connected (s : State) (hello : Json) : State × List Action :=
  let n := s.next
  let mp := Json.mkObj [("_meta", bridgeMeta "2026-07-28")]
  let initId := ownId n "initialize"
  let discId := ownId n "discover"
  let toolsId := ownId n "tools"
  let replayInit : List Action := match s.legacyInit with
    | some init =>
      [.toEmacs (request initId "initialize" (params init))] ++
      (if s.legacyReady then [.toEmacs (notification "notifications/initialized")] else [])
    | none => []
  let s' := { s with
    online := true, next := n + 1,
    own := [key initId, key discId, key toolsId].filter (fun k => k != key initId || s.legacyInit.isSome),
    ownDiscover := some (key discId), ownTools := some (key toolsId),
    quietAcks := s.listens.map (fun l => key (l.getObjValD "id")) }
  (s', [.toEmacs (notification "$/familiar/hello" (some hello))] ++ replayInit ++
       s.listens.map .toEmacs ++
       [.toEmacs (request discId "server/discover" mp), .toEmacs (request toolsId "tools/list" mp)])

/-- The answer here to a request Emacs left open. -/
def answerGone (o : Open) : Action :=
  if o.method == "tools/call" then replyResult o.id (toolError o.modern goneText)
  else replyError o.id emacsUnavailable goneText

/-- Emacs went away: every open request answered, nothing of the connection kept. -/
def disconnected (s : State) : State × List Action :=
  ({ s with online := false, opens := [], own := [], ownTools := none, ownDiscover := none,
            quietAcks := [] },
   s.opens.map answerGone)

/-- One step. -/
def step (s : State) : Event → State × List Action
  | .client j => fromClient s j
  | .emacs j => fromEmacs s j
  | .connected hello => connected s hello
  | .disconnected => disconnected s

/-! ## What is proved -/

/-- The request an action answers, if it is a reply. -/
def Action.answers : Action → Option Json
  | .reply id _ => some id
  | _ => none

theorem answerGone_answers (o : Open) : (answerGone o).answers = some o.id := by
  unfold answerGone
  split <;> rfl

/-- Going away answers each open request exactly once, in order, and leaves none open. -/
theorem disconnected_answers_each (s : State) :
    (step s .disconnected).2.filterMap Action.answers = s.opens.map (·.id) ∧
    (step s .disconnected).1.opens = [] := by
  refine ⟨?_, rfl⟩
  have h : Action.answers ∘ answerGone = some ∘ (·.id) := funext answerGone_answers
  simp only [step, disconnected, List.filterMap_map, h, List.filterMap_eq_map]

/-- While Emacs is away, a request (other than a subscription) gets exactly one reply, to it. -/
theorem offline_request_answered (s : State) (j id : Json) (method : String)
    (hoff : s.online = false) (hreq : classify j = .request id method)
    (hlisten : method ≠ "subscriptions/listen") :
    (step s (.client j)).2.filterMap Action.answers = [id] := by
  have hne : (method == "subscriptions/listen") = false := by simpa using hlisten
  simp only [step, fromClient, hreq, hne, hoff, Bool.false_and, Bool.false_eq_true, ite_false]
  unfold offline
  split <;> (try simp only []) <;> (try split) <;> simp [Action.answers, replyResult, replyError]

/-- No message from Emacs among `acts`. -/
def NoForward (acts : List Action) : Prop := ∀ a ∈ acts, ∀ m, a ≠ .forward m

theorem noForward_recache (s : State) (d t : Option Json) : NoForward (recache s d t).2 := by
  intro a ha m
  unfold recache at ha
  dsimp only at ha
  split at ha <;> simp_all

theorem noForward_toolsChanged (s : State) : NoForward (toolsChanged s) := by
  intro a ha m
  unfold toolsChanged at ha
  split at ha
  · split at ha <;> simp_all
  · simp only [List.mem_map] at ha
    obtain ⟨_, _, rfl⟩ := ha
    simp

/-- An answer to the bridge's own request is not passed to the agent. -/
theorem own_answer_kept (s : State) (j id : Json) (hresp : classify j = .response id)
    (hown : s.own.contains (key id) = true) :
    NoForward (step s (.emacs j)).2 := by
  simp only [step, fromEmacs, hresp, hown, ite_true]
  unfold ownAnswer
  simp only []
  split
  · split
    · intro a ha m
      rcases List.mem_append.mp ha with h | h
      · exact noForward_recache _ _ _ a h m
      · exact noForward_toolsChanged _ a h m
    · exact noForward_recache _ _ _
  · split
    · exact noForward_recache _ _ _
    · intro a ha; simp at ha

end FamiliarMcp.Bridge
