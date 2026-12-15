import MendeleevLean.Common.Driver
import MendeleevLean.Fixes.Simple
open Lean MendeleevLean MendeleevLean.Element MendeleevLean.Element.Data MendeleevLean.Fixes.Simple

/-! Driver for the race of the PATCHED mendeleev against the fixed Lean models.

* `scale`: `element(z).electronegativity(scale=name)`; `name` may be `null`.
  Answer: `null`, `{"num": bits}` or `{"other": type}`, or an exception name.
* `inchi`: `[element(z).inchi, element(z).nist_webbook_url]`
* `ion`:   `Ion(z, 1)` with `q` set to the request charge, then `.name`. -/

def valJson : Val → Json
  | .num x => Json.mkObj [("num", fbits x)]
  | .none => Json.null
  | .other t => Json.mkObj [("other", Json.str t)]

def elemOfZ (z : Nat) : Except String ElemRec :=
  match elements.find? (·.z == z) with
  | some e => .ok e
  | none => .error s!"no element {z}"

def handle (j : Json) : Except String PyRes := do
  match ← getS j "fn" with
  | "scale" =>
    let e ← elemOfZ (← getN j "z")
    let name : Option String ← match ← j.getObjVal? "name" with
      | Json.null => pure none
      | v => pure (some (← v.getStr?))
    match electronegativity (fixedTable e) name with
    | .ok v => return .ok (valJson v)
    | .error c => return .exc c
  | "inchi" =>
    let e ← elemOfZ (← getN j "z")
    return .ok (Json.arr #[Json.str (fixedInchi e.symbol), Json.str (fixedNistUrl e.symbol)])
  | "ion" =>
    let z ← getN j "z"
    let el : MendeleevLean.Ion.ElemData :=
      { z := z, name := ← getS j "name", symbol := "", ionenergies := [], radii := [] }
    match MendeleevLean.Ion.Ion.mk? el (← getI j "q") with
    | .error c => return .exc c
    | .ok i => return .ok (Json.str (fixedName i))
  | f => throw s!"unknown fn {f}"

def main : IO Unit := runDriver handle
