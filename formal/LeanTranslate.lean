-- SPDX-License-Identifier: GPL-3.0-or-later
import Evrostos.Translate
import Lean.Data.Json
import Lean.Util.PtrSet

open Evrostos
open Lean (Json toJson)
open Lasso (Formula)

namespace Bridge

/-- The input is a prefix tree. Source precedence is checked separately. -/
partial def decode : Json → Except String (RFormula String)
  | .str p => pure (.atom p)
  | .arr xs => do
    match xs.toList with
    | [.str op, x] =>
      let a ← decode x
      match op with
      | "!" => return .neg a
      | "rX" => return .next a
      | "rF" => return .eventually a
      | "rG" => return .always a
      | _ => throw "unknown unary operator"
    | [.str op, x, y] =>
      let a ← decode x
      let b ← decode y
      match op with
      | "&" => return .conj a b
      | "|" => return .disj a b
      | "=>" => return .imp a b
      | "rU" => return .until a b
      | "rR" => return .release a b
      | _ => throw "unknown binary operator"
    | _ => throw "invalid operator or arity"
  | _ => throw "expected an atom or application"

-- Pointer identity is local to one serialization. Retaining the keys keeps
-- shared subtrees alive without recursively hashing implication suffixes.
unsafe structure Dag where
  ids : Lean.PtrMap (Formula String) Nat := Lean.mkPtrMap 64
  nodes : Array Json := #[]

private def unary (op : String) (x : Nat) : Json :=
  Json.mkObj [("op", .str op), ("left", toJson x)]

private def binary (op : String) (x y : Nat) : Json :=
  Json.mkObj [("op", .str op), ("left", toJson x), ("right", toJson y)]

/-- Visit children first so each edge refers to an earlier entry. -/
unsafe def visit (φ : Formula String) : StateM Dag Nat := do
  if let some i := (← get).ids.find? φ then
    return i
  let node ← match φ with
    | .atom p => pure (Json.mkObj [("op", .str "atom"), ("atom", .str p)])
    | .not a => do pure (unary "!" (← visit a))
    | .next a => do pure (unary "X" (← visit a))
    | .eventually a => do pure (unary "F" (← visit a))
    | .always a => do pure (unary "G" (← visit a))
    | .and a b => do pure (binary "&" (← visit a) (← visit b))
    | .or a b => do pure (binary "|" (← visit a) (← visit b))
    | .implies a b => do pure (binary "->" (← visit a) (← visit b))
    | .until a b => do pure (binary "U" (← visit a) (← visit b))
    | .release a b => do pure (binary "R" (← visit a) (← visit b))
    | .iff a b => do pure (binary "<->" (← visit a) (← visit b))
    | .tt => pure (Json.mkObj [("op", .str "true")])
    | .ff => pure (Json.mkObj [("op", .str "false")])
  let i := (← get).nodes.size
  modify fun d => { ids := d.ids.insert φ i, nodes := d.nodes.push node }
  return i

unsafe def encode (a : Projections (Formula String)) : Json :=
  let (roots, dag) := ([a.b1, a.b2, a.b3, a.b4].mapM visit).run {}
  Json.mkObj [("ok", .bool true), ("nodes", .arr dag.nodes), ("roots", toJson roots)]

/-- A request binds the protocol revision and sequence number to one source tree. -/
def request (line : String) (expected : Nat) : Except String (RFormula String) := do
  let fields ← (← Json.parse line).getArr?
  match fields.toList with
  | [version, sequence, tree] =>
    unless (← version.getNat?) == 1 && (← sequence.getNat?) == expected do
      throw "unsupported protocol or unexpected request number"
    decode tree
  | _ => throw "expected [version, sequence, tree]"

end Bridge

unsafe def main (args : List String) : IO Unit := do
  let protocol := args == ["--protocol-v1"]
  unless args.isEmpty || args == ["--timing"] || protocol do
    throw (IO.userError "usage: lean_translate [--timing | --protocol-v1]")
  let input ← IO.getStdin
  let output ← IO.getStdout
  let mut sequence := 1
  repeat
    let line ← input.getLine
    if line.isEmpty then break
    let start ← IO.monoNanosNow
    if protocol && line.utf8ByteSize > 4194304 then
      throw (IO.userError "request exceeds 4 MiB")
    let φ ← IO.ofExcept (if protocol then Bridge.request line sequence else Json.parse line >>= Bridge.decode)
    let parsed ← IO.monoNanosNow
    let projections := translate φ
    let translated ← IO.monoNanosNow
    let graph := Bridge.encode projections
    if protocol then
      let response := Json.arr #[toJson 1, toJson sequence, .str "evrostos-lean/1", graph]
      output.putStrLn response.compress
      sequence := sequence + 1
    else
      output.putStrLn graph.compress
    let written ← IO.monoNanosNow
    if args == ["--timing"] then
      output.putStrLn (toJson [parsed - start, translated - parsed, written - translated]).compress
    output.flush
