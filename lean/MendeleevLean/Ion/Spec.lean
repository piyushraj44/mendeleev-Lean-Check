import MendeleevLean.Ion.Model
/-! What `Ion` and the formatting helpers SHOULD do.  These are statements, not
proofs: `Props.lean` proves the ones the code meets and refutes the others. -/
namespace MendeleevLean.Ion

/-- A result is the value `a`. -/
def okIs {α} [BEq α] (r : Except String α) (a : α) : Bool :=
  match r with | .ok b => b == a | .error _ => false

/-- A result is the given exception. -/
def failsWith {α} (r : Except String α) (c : String) : Bool :=
  match r with | .error e => e == c | .ok _ => false

/-- How many extra electrons an atom can sensibly hold: a charge of -3 at the lowest. -/
def minCharge : Int := -3

/-- A sensible ion charge: not 0, not above Z, at most `-minCharge` extra electrons. -/
def SensibleCharge (el : ElemData) (q : Int) : Prop :=
  q ≠ 0 ∧ q ≤ el.z ∧ minCharge ≤ q

/-- The expected name: magnitude then sign, so Cl⁻ is "Chlorine 1- ion". -/
def specName (i : Ion) : String :=
  s!"{i.el.name} {i.q.natAbs}{if i.q > 0 then "+" else "-"} ion"

/-- Spec: the name always uses the magnitude of the charge. -/
def SpecName : Prop := ∀ i : Ion, i.name = specName i

/-- Spec: the constructor only accepts sensible charges. -/
def SpecCharge : Prop :=
  ∀ (el : ElemData) (v : Int), (Ion.mk? el v).isOk → SensibleCharge el v

/-- Spec: an accepted ion never holds more than twice Z electrons. -/
def SpecElectrons : Prop :=
  ∀ (el : ElemData) (v : Int) (i : Ion), Ion.mk? el v = .ok i → i.electrons ≤ 2 * el.z

/-- Spec: asking an ion for its next ionization energy never raises `KeyError`
(a fully ionized ion has none, so the answer would be `None`; an anion's lookup must
not use degree 0). -/
def SpecIeNoKeyError : Prop := ∀ i : Ion, failsWith i.ie "KeyError" = false

/-- Spec: `ea` of a valid ion never raises `KeyError` either. -/
def SpecEaNoKeyError : Prop := ∀ i : Ion, failsWith i.ea "KeyError" = false

/-- Spec: the ionic potential of a valid ion is always defined (an ion with no
reliable radius should give `None`, not a `StatisticsError`). -/
def SpecPotentialDefined : Prop :=
  ∀ i : Ion, failsWith (i.ionicPotential true) "StatisticsError" = false

/-- Spec: `with_uncertainty` works for every finite positive uncertainty and a present
value. -/
def SpecWuPositive : Prop :=
  ∀ (v u : Float) (d : Int), 0 < u → u < 1.0e300 →
    (withUncertainty (some v) (some u) d).toBool = true

/-- Spec: a missing value never raises (it prints "None"). -/
def SpecWuMissing : Prop :=
  ∀ (u : Option Float) (d : Int), (withUncertainty none u d).toBool = true

/-- Spec for `mass_str`'s decimals: `max 0 (-floor log10 u)` places, so an uncertainty
of 12 gives no decimals. -/
def specMassDecimals (u : Float) : Nat := (-(floorInt u.log10)).toNat

end MendeleevLean.Ion
