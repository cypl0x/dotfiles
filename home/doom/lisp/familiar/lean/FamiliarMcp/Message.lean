import FamiliarMcp.Json.Parser
import FamiliarMcp.Json.Printer
import FamiliarMcp.Json.FromToJson
import FamiliarMcp.Version

/-! JSON-RPC messages as the bridge needs to see them: what kind each line is, its id and method,
and the few messages the bridge writes itself.  Parsing is Lean's `Lean.Json`, in the bridge's own
process: Emacs never parses a line twice and never parses one the bridge answers itself. -/
namespace FamiliarMcp.Message
open Lean

/-- What a line is. -/
inductive Kind where
  | request (id : Json) (method : String)
  | notification (method : String)
  | response (id : Json)
  | invalid (why : String)
  deriving Inhabited

/-- An id as a map key: its compact JSON, so `1` and `"1"` differ, as JSON-RPC wants. -/
def key (id : Json) : String := id.compress

/-- The kind of a parsed message. -/
def classify (j : Json) : Kind :=
  match j with
  | .obj _ =>
    let id? := (j.getObjVal? "id").toOption
    match (j.getObjValAs? String "method").toOption, id? with
    | some m, some id =>
      match id with
      | .str _ | .num _ => .request id m
      | _ => .invalid "the id must be a string or a number"
    | some m, none => .notification m
    | none, some id =>
      if (j.getObjVal? "result").isOk || (j.getObjVal? "error").isOk then .response id
      else .invalid "neither a request, a notification nor a response"
    | none, none => .invalid "neither a request, a notification nor a response"
  | .arr _ => .invalid "one JSON-RPC object per line (batches are not part of MCP)"
  | _ => .invalid "not a JSON object"

/-- A line's bytes as JSON. -/
def parse (line : ByteArray) : Except String Json :=
  match String.fromUTF8? line with
  | none => .error "not UTF-8"
  | some s => Json.parse s

/-- A message as one line's bytes, newline included (`compress` escapes every newline inside). -/
def render (j : Json) : ByteArray := (j.compress ++ "\n").toUTF8

/-- `params._meta` of a message, or null. -/
def metaOf (j : Json) : Json := (j.getObjValD "params").getObjValD "_meta"

/-- The modern protocol version a request names in its `_meta`, if any. -/
def modernVersion? (j : Json) : Option String :=
  ((metaOf j).getObjValAs? String "io.modelcontextprotocol/protocolVersion").toOption

/-- A request's params, or null. -/
def params (j : Json) : Json := j.getObjValD "params"

/-- A result response. -/
def result (id : Json) (r : Json) : Json :=
  Json.mkObj [("jsonrpc", "2.0"), ("id", id), ("result", r)]

/-- An error response. -/
def error (id : Json) (code : Int) (message : String) (data : Option Json := none) : Json :=
  Json.mkObj [("jsonrpc", "2.0"), ("id", id),
    ("error", Json.mkObj ([("code", toJson code), ("message", toJson message)] ++
      (match data with | some d => [("data", d)] | none => [])))]

/-- A notification. -/
def notification (method : String) (params : Option Json := none) : Json :=
  Json.mkObj (([("jsonrpc", "2.0"), ("method", toJson method)] : List (String × Json)) ++
    (match params with | some p => [("params", p)] | none => []))

/-- A request. -/
def request (id : Json) (method : String) (params : Json) : Json :=
  Json.mkObj [("jsonrpc", "2.0"), ("id", id), ("method", toJson method), ("params", params)]

/-- The `_meta` of a modern request the bridge sends itself. -/
def bridgeMeta (version : String) : Json :=
  Json.mkObj [("io.modelcontextprotocol/protocolVersion", toJson version),
    ("io.modelcontextprotocol/clientCapabilities", Json.mkObj []),
    ("io.modelcontextprotocol/clientInfo",
      Json.mkObj [("name", "familiar-mcp"), ("version", toJson FamiliarMcp.version)])]

end FamiliarMcp.Message
