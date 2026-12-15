import MendeleevLean.Common.Driver
import MendeleevLean.Electronegativity.Model
open Lean MendeleevLean MendeleevLean.Electronegativity

/-! Driver for the electronegativity race.  One JSON request per line, with `"fn"`
naming the function.  Floats are IEEE bit patterns; `null` is Python `None`.
NaN results are sent with one canonical bit pattern (the sign/payload of a NaN is
hardware dependent and carries no meaning). -/

/-- Float result, with NaN canonicalised. -/
def outF (x : Float) : Json :=
  if x.isNaN then Json.num (0x7ff8000000000000 : Nat) else fbits x

def outOF : Option Float → Json
  | none => Json.null
  | some x => outF x

def kindStr : NumKind → String
  | .array1 => "array"
  | .scalar => "scalar"

def getOF (j : Json) (k : String) : Except String (Option Float) := do
  let v ← j.getObjVal? k
  if v.isNull then return none else return some (← ofBits v)

def getFs (j : Json) (k : String) : Except String (List Float) := do
  let a ← (← j.getObjVal? k).getArr?
  a.toList.mapM ofBits

def getOFs (j : Json) (k : String) : Except String (List (Option Float)) := do
  let a ← (← j.getObjVal? k).getArr?
  a.toList.mapM fun v => if v.isNull then pure none else some <$> ofBits v

/-- `[[degree, energy-or-null], ...]` -/
def getIE (j : Json) (k : String) : Except String IonEnergies := do
  let a ← (← j.getObjVal? k).getArr?
  a.toList.mapM fun p => do
    let r ← p.getArr?
    let d ← r[0]!.getInt?
    let e ← if r[1]!.isNull then pure none else some <$> ofBits r[1]!
    return (d, e)

def getB (j : Json) (k : String) : Except String Bool := do (← j.getObjVal? k).getBool?

def res (r : PyM Float) : Except String PyRes :=
  match r with
  | .ok v => .ok (.ok (outF v))
  | .error e => .ok (.exc e.name)

def resO (r : PyM (Option Float)) : Except String PyRes :=
  match r with
  | .ok v => .ok (.ok (outOF v))
  | .error e => .ok (.exc e.name)

def numJson (k : NumKind) (v : Float) (approx : Bool) : Json :=
  Json.mkObj [("kind", Json.str (kindStr k)), ("v", outF v), ("approx", Json.bool approx)]

def handle (j : Json) : Except String PyRes := do
  match ← getS j "fn" with
  | "n_effective" =>
    match nEffective (← getI j "n") (← getS j "source") with
    | .ok v => return .ok (outOF v)
    | .error e => return .exc e.name
  | "interpolate" =>
    match interpolate (← getF j "x") (← getFs j "xs") (← getOFs j "ys") with
    | .ok r => return .ok (numJson r.kind r.v r.extrapolated)
    | .error e => return .exc e.name
  | "allred_rochow" => res (allredRochow (← getOF j "zeff") (← getOF j "radius"))
  | "cottrell_sutton" => res (cottrellSutton (← getOF j "zeff") (← getOF j "radius"))
  | "gordy" => res (gordy (← getOF j "zeff") (← getOF j "radius"))
  | "generic" =>
    res (generic (← getOF j "zeff") (← getOF j "radius") (← getF j "rpow") (← getF j "apow"))
  | "li_xue" => res (liXue (← getOF j "ie") (← getOF j "radius") (← getI j "n"))
  | "martynov_batsanov" => return .ok (outF (martynovBatsanov (← getFs j "ies")))
  | "mulliken" =>
    return .ok (outOF (mulliken (← getOF j "ie") (← getOF j "ea") (← getB j "miz")))
  | "nagle" => res (nagle (← getI j "nv") (← getF j "pol"))
  | "sanderson" =>
    let kind ← match ← getS j "kind" with
      | "float" => pure Operand.pyFloat
      | "np" => pure Operand.npScalar
      | "array" => pure Operand.array1
      | k => throw s!"bad kind {k}"
    match sanderson (← getOF j "radius") (← getF j "ng") kind with
    | .ok (k, v) =>
      return .ok (match k with
        | none => outF v
        | some k => numJson k v false)
    | .error e => return .exc e.name
  | "hardness" => resO (hardness (← getIE j "ie") (← getOF j "ea") (← getI j "charge"))
  | "softness" => resO (softness (← getIE j "ie") (← getOF j "ea") (← getI j "charge"))
  | "electrophilicity" => resO (electrophilicity (← getIE j "ie") (← getOF j "ea"))
  | "mulliken_el" =>
    resO (enMulliken (← getIE j "ie") (← getOF j "ea") (← getI j "charge") (← getB j "miz"))
  | "nagle_el" => resO (enNagle (← getI j "nv") (← getOF j "pol"))
  | "martynov_el" =>
    return .ok (outOF (enMartynovBatsanov (← getIE j "ie") (← getI j "nv")))
  | "li_xue_el" =>
    let radii ← (← (← j.getObjVal? "radii").getArr?).toList.mapM fun r => do
      let a ← r.getArr?
      let sp ← if a[2]!.isNull then pure none else some <$> a[2]!.getStr?
      let io ← if a[3]!.isNull then pure none else some <$> ofBits a[3]!
      let cr ← if a[4]!.isNull then pure none else some <$> ofBits a[4]!
      pure ({ charge := ← a[0]!.getInt?, coordination := ← a[1]!.getStr?,
              spin := sp, ionic := io, crystal := cr } : IonicRadius)
    let cj ← j.getObjVal? "charge"
    let charge : Option Int := match cj.getInt? with | .ok c => some c | .error _ => none
    match enLiXue (← getIE j "ie") radii (← getI j "max_n") charge (← getS j "radius") with
    | .ok l =>
      return .ok (Json.arr (l.toArray.map fun ((c, s), v) =>
        Json.arr #[Json.str c, (match s with | some s => Json.str s | none => Json.null), outF v]))
    | .error e => return .exc e.name
  | "sanderson_el" =>
    let rows ← (← (← j.getObjVal? "rows").getArr?).toList.mapM fun r => do
      let a ← r.getArr?
      let v ← if a[1]!.isNull then pure none else some <$> ofBits a[1]!
      pure ((← a[0]!.getInt?, v) : Int × Option Float)
    match enSanderson (← getI j "z") (← getOF j "radius") rows with
    | .ok (k, v) =>
      return .ok (match k with
        | none => outF v
        | some k => numJson k v (k == .scalar))
    | .error e => return .exc e.name
  | "delta_n" =>
    let e1 := (← getIE j "ie1", ← getOF j "ea1")
    let e2 := (← getIE j "ie2", ← getOF j "ea2")
    resO (deltaN e1 e2 (← getI j "c1") (← getI j "c2") (← getB j "miz"))
  | f => throw s!"unknown fn {f}"

def main : IO Unit := runDriver handle
