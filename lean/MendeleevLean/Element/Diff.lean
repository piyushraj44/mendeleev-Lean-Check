import MendeleevLean.Common.Driver
import MendeleevLean.Element.Model
open Lean MendeleevLean MendeleevLean.Element

/-! Driver for the Element/Isotope race.  Requests carry the data the Python code reads. -/

/-- `null` or float bits -/
def optF (j : Json) : Except String (Option Float) :=
  match j with
  | .null => return none
  | j => return some (← ofBits j)

def optS (j : Json) : Except String (Option String) :=
  match j with
  | .null => return none
  | j => return some (← j.getStr?)

def fieldOptF (j : Json) (k : String) : Except String (Option Float) := do optF (← j.getObjVal? k)
def fieldOptS (j : Json) (k : String) : Except String (Option String) := do optS (← j.getObjVal? k)

def optFJson : Option Float → Json
  | some x => fbits x
  | none => Json.null

/-- `{"num": bits}`, `null`, or `{"other": type}` -/
def valJson : Val → Json
  | .num x => Json.mkObj [("num", fbits x)]
  | .none => Json.null
  | .other t => Json.mkObj [("other", Json.str t)]

def parseVal (j : Json) : Except String Val :=
  match j with
  | .null => return .none
  | j =>
    match j.getObjVal? "num", j.getObjVal? "other" with
    | .ok n, _ => return .num (← ofBits n)
    | _, .ok o => return .other (← o.getStr?)
    | _, _ => throw "bad val"

def resOf : Except String Val → PyRes
  | .ok v => .ok (valJson v)
  | .error c => .exc c

/-- Entry: `{"m": {"ok": val}}`, `{"m": {"exc": cls}}` or `{"v": bits|null}` -/
def parseEntry (j : Json) : Except String Entry := do
  match j.getObjVal? "m" with
  | .ok m =>
    match m.getObjVal? "exc" with
    | .ok c => return .method (.error (← c.getStr?))
    | .error _ => return .method (.ok (← parseVal (← m.getObjVal? "ok")))
  | .error _ => return .stored (← fieldOptF j "v")

def parseTable (j : Json) : Except String (String → Entry) := do
  let kinds ← j.getObjVal? "kinds"
  let pairs ← scaleNames.mapM fun n => do return (n, ← parseEntry (← kinds.getObjVal? n))
  return fun n => (pairs.find? (·.1 == n)).map (·.2) |>.getD (.stored none)

def parseIsos (j : Json) : Except String (List Iso) := do
  let arr ← (← j.getObjVal? "isos").getArr?
  arr.toList.mapM fun p => do
    let a ← p.getArrVal? 0
    let ab ← p.getArrVal? 1
    return { massNumber := ← a.getInt?, abundance := ← optF ab : Iso }

def parseOx (j : Json) : Except String (List Ox) := do
  let arr ← (← j.getObjVal? "states").getArr?
  arr.toList.mapM fun p => do
    return { state := ← (← p.getArrVal? 0).getInt?, category := ← optS (← p.getArrVal? 1) : Ox }

def parseKind (j : Json) : Except String AttrKind := do
  match ← getS j "k" with
  | "missing" => return .missing
  | "none" => return .none
  | "method" => return .method
  | "num" => return .num (← getF j "v")
  | "str" => return .str (← getS j "s")
  | "raises" => return .raises (← getS j "c")
  | k => throw s!"bad kind {k}"

def handle (j : Json) : Except String PyRes := do
  match ← getS j "fn" with
  | "scales_get" =>
    let table ← parseTable j
    match scales table (← fieldOptS j "name") with
    | .error c => return .exc c
    | .ok (.names l) => return .ok (Json.mkObj [("names", Json.arr (l.map Json.str).toArray)])
    | .ok (.entry (.method _)) => return .ok (Json.mkObj [("callable", Json.bool true)])
    | .ok (.entry (.stored v)) => return .ok (Json.mkObj [("stored", optFJson v)])
  | "electronegativity" =>
    return resOf (electronegativity (← parseTable j) (← fieldOptS j "scale"))
  | "mass_number" =>
    match massNumber (← fieldOptF j "aw") (← parseIsos j) with
    | .ok a => return .ok (toJson a)
    | .error c => return .exc c
  | "neutrons" =>
    match neutrons (← fieldOptF j "aw") (← parseIsos j) (← getI j "z") with
    | .ok a => return .ok (toJson a)
    | .error c => return .exc c
  | "is_stable" =>
    let r ← (← j.getObjVal? "rad").getBool?
    return .ok (Json.bool (isStable r))
  | "point" =>
    let pts ← (← (← j.getObjVal? "pts").getArr?).toList.mapM optF
    match transitionPoint pts with
    | .ok (v, w) => return .ok (Json.arr #[optFJson v, Json.bool w])
    | .error c => return .exc c
  | "inchi" =>
    let s ← getS j "symbol"
    return .ok (Json.arr #[Json.str (inchi s), Json.str (nistUrl s)])
  | "ox" =>
    match oxidationStates (← fieldOptS j "category") (← parseOx j) with
    | .ok l => return .ok (Json.arr (l.map toJson).toArray)
    | .error c => return .exc c
  | "unit" =>
    let kind ← parseKind (← j.getObjVal? "kind")
    match unitAccess (← getS j "name") kind (← fieldOptS j "unit") with
    | .err c => return .exc c
    | .none => return .ok Json.null
    | .quantityStr s u => return .ok (Json.mkObj [("qs", Json.str s), ("unit", Json.str u)])
    | .quantity x u => return .ok (Json.mkObj [("q", fbits x), ("unit", Json.str u)])
  | f => throw s!"unknown fn {f}"

def main : IO Unit := runDriver handle
