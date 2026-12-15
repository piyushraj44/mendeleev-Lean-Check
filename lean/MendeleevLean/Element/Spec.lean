import MendeleevLean.Element.Model
import MendeleevLean.Element.Data
/-! What the Element / Isotope code SHOULD do, as predicates over the model.
The docstrings of mendeleev are the source of the requirements. -/
namespace MendeleevLean.Element.Spec
open MendeleevLean.Element MendeleevLean.Element.Data

/-! ## Glue between the generated data and the model -/

/-- The `scales` dict of one element as a lookup function. -/
def tableOf (e : ElemRec) : String → Entry :=
  fun n => ((e.scales.find? (·.1 == n)).map (·.2)).getD (.stored none)

def isoOf (i : IsoRec) : Iso := { massNumber := i.a, abundance := i.abundance }

def massNumberOf (e : ElemRec) : Except String Int :=
  massNumber e.atomicWeight (e.isotopes.map isoOf)

def attrKind : String → AttrKind
  | "method" => .method
  | "missing" => .missing
  | _ => .num 1.0

/-- `obj.<attr>_u` for a row of the unit registry (the object holds a number). -/
def accessRow (r : UnitRec) : UnitRes := unitAccess (r.attr ++ "_u") (attrKind r.kind) (some r.unit)

/-! ## Electronegativity -/

/-- "Every advertised scale name returns a number or None" (docstring of
`electronegativity_scales`: "Available electronegativity scales"; `electronegativity`
returns `float`). -/
def scaleGivesNumberOrNone (t : String → Entry) (name : String) : Bool :=
  match electronegativity t (some name) with
  | .ok (.num _) => true
  | .ok .none => true
  | _ => false

/-! ## Isotope stability -/

/-- Every truly stable nuclide occurs in nature, so a stable isotope has a measured
natural abundance. -/
def stableIsNatural (i : IsoRec) : Bool :=
  !isStable i.radioactive || i.abundance.isSome

/-! ## Mass number -/

/-- Longest-lived isotope: the one with the largest half life among those with a known one. -/
def longestLived (isos : List IsoRec) : Option Nat :=
  let known := isos.filterMap fun i => i.halfLifeS.map fun h => (i.a, h)
  match known with
  | [] => none
  | h :: t => some (t.foldl (fun best x => if x.2 > best.2 then x else best) h).1

/-- No natural abundance is known for any isotope. -/
def noNaturalIsotope (e : ElemRec) : Bool := e.isotopes.all (·.abundance.isNone)

/-- Docstring: "mass number of the most abundant natural stable isotope".  For an element
with no natural isotope the sensible answer is the longest-lived isotope. -/
def massNumberSpec (e : ElemRec) : Bool :=
  !noNaturalIsotope e ||
    match massNumberOf e, longestLived e.isotopes with
    | .ok a, some b => a == b
    | _, _ => true

/-! ## InChI -/

/-- The IUPAC standard InChI string starts with exactly `InChI=1S/`. -/
def inchiPrefixOk (symbol : String) : Bool := (inchi symbol).startsWith "InChI=1S/"

/-! ## Units -/

/-- A registered property gives a `pint` quantity (or `None` for a missing value). -/
def givesQuantity : UnitRes → Bool
  | .quantity _ _ => true
  | .none => true
  | _ => false

/-- The unit that the formula behind a property dictates, where the code documents one. -/
def formulaUnit : String → Option String
  | "electronegativity_allred_rochow" => some "e/pm^2"   -- Zeff / r^2 with Zeff in e, r in pm
  | "miedema_molar_volume" => some "cm^3/mol"             -- a molar volume
  | _ => none

def unitMatchesFormula (r : UnitRec) : Bool :=
  match formulaUnit r.attr with
  | some u => r.unit == u
  | none => true

end MendeleevLean.Element.Spec
