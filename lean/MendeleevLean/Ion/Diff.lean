import MendeleevLean.Common.Driver
import MendeleevLean.Ion.Model
open Lean MendeleevLean MendeleevLean.Ion

/-- Wrap an `Except String α` as a driver answer. -/
def ans {α} (f : α → Json) : Except String α → PyRes
  | .ok a => .ok (f a)
  | .error c => .exc c

def optF (j : Json) (k : String) : Except String (Option Float) := do
  match ← j.getObjVal? k with
  | Json.null => return none
  | v => return some (← ofBits v)

def parseElem (j : Json) : Except String ElemData := do
  let ie ← (← (← j.getObjVal? "ie").getArr?).toList.mapM fun p => do
    let a ← p.getArr?
    return ((← a[0]!.getInt?), (← ofBits a[1]!))
  let radii ← (← (← j.getObjVal? "radii").getArr?).toList.mapM fun p => do
    let a ← p.getArr?
    return ({ charge := ← a[0]!.getInt?, r := ← ofBits a[1]!, mostReliable := ← a[2]!.getBool? } : Radius)
  return { z := ← getN j "z", name := ← getS j "name", symbol := ← getS j "sym",
           ionenergies := ie, radii := radii }

def handle (j : Json) : Except String PyRes := do
  match ← getS j "fn" with
  | "ion" =>
    let el ← parseElem j
    let q ← getI j "q"
    let attr ← getS j "attr"
    match Ion.mk? el q with
    | .error c => return .exc c
    | .ok i =>
      match attr with
      | "q" => return .ok (Json.num i.q)
      | "electrons" => return .ok (Json.num i.electrons)
      | "name" => return .ok (Json.str i.name)
      | "ie" => return ans fbits i.ie
      | "ea" => return ans fbits i.ea
      | "symbol" => return .ok (Json.str i.unicodeSymbol)
      | "ip_rel" => return ans fbits (i.ionicPotential true)
      | "ip_all" => return ans fbits (i.ionicPotential false)
      | a => throw s!"unknown attr {a}"
  | "wu" =>
    return ans Json.str (withUncertainty (← optF j "v") (← optF j "u") (← getI j "digits"))
  | "mass" =>
    let rad ← (← j.getObjVal? "rad").getBool?
    return ans Json.str (massStr (← optF j "w") (← optF j "u") rad)
  | "oxides" =>
    let ox ← (← (← j.getObjVal? "ox").getArr?).toList.mapM (·.getInt?)
    return .ok (Json.arr ((oxides (← getS j "sym") ox).map Json.str).toArray)
  | f => throw s!"unknown fn {f}"

def main : IO Unit := runDriver handle
