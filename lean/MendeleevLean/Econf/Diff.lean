import MendeleevLean.Common.Driver
import MendeleevLean.Econf.Model
open Lean MendeleevLean MendeleevLean.Econf

/-- Parse failures and every other Python exception become `.exc`. -/
def res {α} (r : Py α) (f : α → Json) : PyRes :=
  match r with
  | .ok a => .ok (f a)
  | .error e => .exc e

def keyJ (k : Key) : Json := Json.arr #[toJson k.1, toJson k.2]
def itemJ (p : Key × Nat) : Json := Json.arr #[toJson p.1.1, toJson p.1.2, toJson p.2]
def confJ (c : Conf) : Json := Json.arr (c.map itemJ).toArray

def getB (j : Json) (k : String) : Except String Bool := do (← j.getObjVal? k).getBool?
def getOS (j : Json) (k : String) : Except String (Option String) :=
  match j.getObjVal? k with
  | .ok .null => .ok none
  | .ok v => do return some (← v.getStr?)
  | .error e => .error e

def handle (j : Json) : Except String PyRes := do
  let fn ← getS j "fn"
  let conf ← getS j "conf"
  match parse conf with
  | .error e => return .exc e        -- every method first builds the object
  | .ok c =>
    match fn with
    | "conf" => return .ok (confJ c)
    | "to_str" => return .ok (toJson (toStr c))
    | "ne" => return .ok (toJson (ne c))
    | "max_n" => return res (maxN c) toJson
    | "max_l" => return res (maxL c (← getI j "n")) toJson
    | "electrons_per_shell" =>
      return res (electronsPerShell c) fun l => Json.arr (l.map fun (s, v) => Json.arr #[toJson s, toJson v]).toArray
    | "shell2int" =>
      return res (shell2int c) fun l => Json.arr (l.map fun (a, b, d) => Json.arr #[toJson a, toJson b, toJson d]).toArray
    | "last_subshell" =>
      return res (lastSubshell c (← getS j "wrt")) fun p => Json.arr #[keyJ p.1, toJson p.2]
    | "nvalence" =>
      return res (nvalence c (← getS j "block") (← getI j "period") (← getOS j "method")) toJson
    | "spin_occupations" =>
      return res (spinOccupations c) fun l => Json.arr (l.map fun (k, (a, b, d, e)) =>
        Json.arr #[toJson k.1, toJson k.2, toJson a, toJson b, toJson d, toJson e]).toArray
    | "unpaired" => return res (unpairedElectrons c) toJson
    | "magmom" => return res (magneticMoment c) fbits
    | "ionize" => return res (ionize c (← getI j "n")) fun r => toJson (toStr r)
    | "sort" => return .ok (confJ (sortConf c))
    | "largest_core" =>
      return .ok (match getLargestCore c with
        | none => Json.null
        | some (s, core) => Json.arr #[toJson s, toJson (toStr core)])
    | "get_valence" => return res (getValence c) fun r => toJson (toStr r)
    | "slater" =>
      return res (slaterScreening c (← getI j "n") (← getS j "o") (← getB j "alle")) fbits
    | f => throw s!"unknown fn {f}"

def main : IO Unit := runDriver handle
