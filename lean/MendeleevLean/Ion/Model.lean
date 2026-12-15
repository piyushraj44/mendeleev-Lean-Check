import MendeleevLean.Ion.Format
/-! Mirror of `mendeleev/ion.py` (class `Ion`) at b30426e.

The element's data is passed in (`ElemData`) so the model is pure.  Python
exceptions are the `String` of `Except String _` (the class name). -/
namespace MendeleevLean.Ion

/-- One `IonicRadius` row: charge, `ionic_radius`, `most_reliable` (None counts as false). -/
structure Radius where
  charge : Int
  r : Float
  mostReliable : Bool

/-- The parts of an `Element` that `Ion` reads. -/
structure ElemData where
  z : Nat
  name : String
  symbol : String
  ionenergies : List (Int × Float)   -- the `ionenergies` dict
  radii : List Radius                -- `ionic_radii`

/-- An ion: element data plus the stored charge `_q`. -/
structure Ion where
  el : ElemData
  q : Int

/-- ion.py:32-39, the `q` setter.
```
if value == 0: raise ValueError
elif value > self.Z: raise ValueError
else: self._q = int(value)
```
There is no lower bound. -/
def Ion.mk? (el : ElemData) (v : Int) : Except String Ion :=
  if v == 0 then .error "ValueError"
  else if v > (el.z : Int) then .error "ValueError"
  else .ok ⟨el, v⟩

/-- ion.py:51-53 `electrons = Z - q`. -/
def Ion.electrons (i : Ion) : Int := (i.el.z : Int) - i.q

/-- ion.py:55-58: `sign = "+" if charge > 0 else "-"`, `f"{name} {charge}{sign} ion"`. -/
def Ion.name (i : Ion) : String :=
  let sign := if i.q > 0 then "+" else "-"
  s!"{i.el.name} {i.q}{sign} ion"

/-- dict lookup; `KeyError` when the key is missing. -/
def lookup (d : List (Int × Float)) (k : Int) : Except String Float :=
  match d.find? (·.1 == k) with
  | some (_, v) => pure v
  | none => .error "KeyError"

/-- ion.py:60-62 `ie = ionenergies[q + 1]`. -/
def Ion.ie (i : Ion) : Except String Float := lookup i.el.ionenergies (i.q + 1)

/-- ion.py:64-66 `ea = ionenergies[q]`. -/
def Ion.ea (i : Ion) : Except String Float := lookup i.el.ionenergies i.q

/-- ion.py:68-70 `radius`: the radii with `r.charge == self.charge`. -/
def Ion.radius (i : Ion) : List Radius := i.el.radii.filter (·.charge == i.q)

/-- ion.py:72-95, the superscript table applied to the sign / digits. -/
def sup : Char → Char
  | '+' => '⁺' | '-' => '⁻' | '0' => '⁰' | '1' => '¹'
  | '2' => '²' | '3' => '³' | '4' => '⁴' | '5' => '⁵'
  | '6' => '⁶' | '7' => '⁷' | '8' => '⁸' | '9' => '⁹'
  | c => c

/-- ion.py:72-95 `unicode_ion_symbol`: `abs(charge) != 1` puts the magnitude first. -/
def Ion.unicodeSymbol (i : Ion) : String :=
  let sign := if i.q > 0 then "+" else "-"
  let tmpl := if i.q.natAbs != 1 then toString i.q.natAbs ++ sign else sign
  i.el.symbol ++ String.ofList (tmpl.toList.map sup)

/-- ion.py:97-111 `ionic_potential`: `q / mean(radii)`.  `StatisticsError` on an empty
list, `ZeroDivisionError` for a zero mean. -/
def Ion.ionicPotential (i : Ion) (mostReliable : Bool := true) : Except String Float :=
  let rs := (i.radius.filter (fun r => !mostReliable || r.mostReliable)).map (·.r)
  match meanFloat rs with
  | none => throw "StatisticsError"
  | some m => if m == 0.0 then throw "ZeroDivisionError" else pure (Float.ofInt i.q / m)

end MendeleevLean.Ion
