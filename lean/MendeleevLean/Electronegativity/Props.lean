import MendeleevLean.Electronegativity.Model
import MendeleevLean.Electronegativity.Spec
/-! Claims about the electronegativity and reactivity code, checked by Lean.

Floating-point facts are concrete evaluations closed with `native_decide`
(no Mathlib, so no statements over the reals).  Each theorem is either an
agreement between the model of the library (`Model.lean`) and the textbook
definition (`Spec.lean`), or a refutation by a concrete counterexample.  The
element data are the values stored in the mendeleev database (eV, pm, bohr³). -/
namespace MendeleevLean.Electronegativity
open Spec

/-! ### Sample data: H, C, O, F, Na, Cl from the library's database -/

structure El where
  ip : Float      -- first ionization energy (eV)
  ip2 : Option Float
  ea : Float      -- electron affinity (eV)
  zeff : Float    -- `Element.zeff()` (Slater)
  rad : Float     -- `covalent_radius_pyykko` (pm)
  pol : Float     -- `dipole_polarizability` (bohr³)
  nv : Int        -- `nvalence()`

def ieOf (e : El) : IonEnergies := [(1, some e.ip), (2, e.ip2)]

def H  : El := ⟨13.598434599702, none, 0.754195, 1.0, 32.0, 4.50711, 1⟩
def C  : El := ⟨11.260288, some 24.383143, 1.262119, 3.25, 75.0, 11.3, 4⟩
def O  : El := ⟨13.618055, some 35.12112, 1.4611135, 4.55, 63.0, 5.3, 6⟩
def F  : El := ⟨17.42282, some 34.97081, 3.4011897000000006, 5.2, 64.0, 3.74, 7⟩
def Na : El := ⟨5.13907696, some 47.28636, 0.547926, 2.1999999999999993, 155.0, 162.7, 1⟩
def Cl : El := ⟨12.967633, some 23.81364, 3.612725, 6.1, 99.0, 14.6, 7⟩
def samples : List El := [H, C, O, F, Na, Cl]

def okF (r : PyM Float) : Option Float := match r with | .ok v => some v | .error _ => none
def okO (r : PyM (Option Float)) : Option Float := match r with | .ok v => v | .error _ => none
def raises (r : PyM α) (c : PyExc) : Bool := match r with | .error x => x == c | .ok _ => false
/-- Agreement up to relative error `1e-12`. -/
def close (a b : Float) : Bool := (a - b).abs ≤ 1e-12 * b.abs
/-- Agreement to three decimals. -/
def near (a b : Float) : Bool := (a - b).abs < 1e-3

/-! ### Agreements with the textbook definitions -/

/-- Mulliken `χ = (I + A) / 2`, bit for bit. -/
theorem mulliken_matches_spec :
    samples.all (fun e => okO (enMulliken (ieOf e) (some e.ea) 0 false)
      == some (Spec.mulliken e.ip e.ea)) = true := by native_decide

/-- Hardness `η = (I − A) / 2`, bit for bit. -/
theorem hardness_matches_spec :
    samples.all (fun e => okO (hardness (ieOf e) (some e.ea) 0)
      == some (Spec.hardness e.ip e.ea)) = true := by native_decide

/-- Softness `S = 1 / (2η)`, bit for bit. -/
theorem softness_matches_spec :
    samples.all (fun e => okO (softness (ieOf e) (some e.ea) 0)
      == some (Spec.softness (Spec.hardness e.ip e.ea))) = true := by native_decide

/-- The library's hardness is half of the Parr 1999 definition `η = I − A`. -/
theorem hardness_is_half_of_parr :
    samples.all (fun e => okO (hardness (ieOf e) (some e.ea) 0)
      == some (Spec.hardnessParr e.ip e.ea / 2.0)) = true := by native_decide

/-- Allred–Rochow `Z_eff / r²`, bit for bit. -/
theorem allred_rochow_matches_spec :
    samples.all (fun e => okF (allredRochow (some e.zeff) (some e.rad))
      == some (Spec.allredRochow e.zeff e.rad)) = true := by native_decide

/-- Gordy `Z_eff / r`, bit for bit. -/
theorem gordy_matches_spec :
    samples.all (fun e => okF (gordy (some e.zeff) (some e.rad))
      == some (Spec.gordy e.zeff e.rad)) = true := by native_decide

/-- Cottrell–Sutton `√(Z_eff / r)`, bit for bit. -/
theorem cottrell_sutton_matches_spec :
    samples.all (fun e => okF (cottrellSutton (some e.zeff) (some e.rad))
      == some (Spec.cottrellSutton e.zeff e.rad)) = true := by native_decide

/-- Nagle `∛(n / α)`: `pow(x, 1/3)` against the true cube root, to 1e-12. -/
theorem nagle_matches_spec :
    samples.all (fun e => match okF (nagle e.nv e.pol) with
      | some v => close v (Spec.nagle (Float.ofInt e.nv) e.pol)
      | none => false) = true := by native_decide

/-- Li–Xue `n* √(I/Ry) 100 / r` with a made-up radius of 100 pm and `n = 3`
(`n* = 2.89`), bit for bit. -/
theorem li_xue_matches_spec :
    samples.all (fun e => okF (liXue (some e.ip) (some 100.0) 3)
      == some (Spec.liXue 2.89 e.ip 100.0)) = true := by native_decide

/-- Martynov–Batsanov for fewer than 8 energies is the left-to-right mean. -/
theorem martynov_matches_spec_small :
    martynovBatsanov [11.260288, 24.383143, 47.88778, 64.4939]
      == Spec.martynovBatsanov [11.260288, 24.383143, 47.88778, 64.4939] := by native_decide

/-- Parr–Pearson `ΔN` for Na and Cl, bit for bit against the textbook formula. -/
theorem delta_n_matches_spec :
    okO (deltaN (ieOf Na, some Na.ea) (ieOf Cl, some Cl.ea) 0 0 true)
      == some (Spec.deltaN (Spec.mulliken Na.ip Na.ea) (Spec.mulliken Cl.ip Cl.ea)
                 (Spec.hardness Na.ip Na.ea) (Spec.hardness Cl.ip Cl.ea)) := by native_decide

/-! ### Electrophilicity: the code is not the textbook formula (EN-001) -/

/-- Electrophilicity of the data with the library's own `hardness()`. -/
def specOmegaLib (e : El) : Float :=
  Spec.electrophilicity (Spec.chemicalPotential e.ip e.ea) (Spec.hardness e.ip e.ea)

/-- The code equals `μ² / (2η)` when `η = I − A` (Parr 1999). -/
theorem electrophilicity_matches_parr_hardness :
    samples.all (fun e => okO (electrophilicity (ieOf e) (some e.ea))
      == some (Spec.electrophilicity (Spec.chemicalPotential e.ip e.ea)
                 (Spec.hardnessParr e.ip e.ea))) = true := by native_decide

/-- REFUTED: with the library's own hardness `(I − A)/2` the textbook value is
exactly twice what `electrophilicity()` returns, for every sample. -/
theorem electrophilicity_is_half_of_spec :
    samples.all (fun e => okO (electrophilicity (ieOf e) (some e.ea))
      == some (specOmegaLib e / 2.0)) = true := by native_decide

/-- Concrete counterexample, fluorine: the code gives about 3.87 eV, the textbook
formula with the library's hardness about 7.73 eV. -/
theorem electrophilicity_fluorine_disagrees :
    (okO (electrophilicity (ieOf F) (some F.ea)) == some (specOmegaLib F)) = false
    ∧ close (specOmegaLib F) 7.7316 = false := by native_decide

/-- The two numbers for fluorine, to three digits. -/
theorem electrophilicity_fluorine_values :
    (match okO (electrophilicity (ieOf F) (some F.ea)) with
      | some v => near v 3.8658 | none => false) = true
    ∧ near (specOmegaLib F) 7.7316 = true := by native_decide

/-- REFUTED (docs): the docstring `ω = μ / (2η)`, without the square, gives a
negative number for fluorine, nothing like the code's positive 3.87. -/
theorem electrophilicity_docstring_formula_wrong :
    (Spec.electrophilicityDocstring (Spec.chemicalPotential F.ip F.ea) (Spec.hardness F.ip F.ea) < 0.0)
      = true
    ∧ (okO (electrophilicity (ieOf F) (some F.ea)) == some
        (Spec.electrophilicityDocstring (Spec.chemicalPotential F.ip F.ea)
          (Spec.hardness F.ip F.ea))) = false := by native_decide

/-! ### Docstrings of Cottrell–Sutton and Gordy (EN-004) -/

/-- REFUTED (docs): both docstrings say "according to the definition of Allred and
Rochow", but neither function returns the Allred–Rochow value. -/
theorem cottrell_sutton_gordy_are_not_allred_rochow :
    (okF (cottrellSutton (some F.zeff) (some F.rad)) == okF (allredRochow (some F.zeff) (some F.rad))) = false
    ∧ (okF (gordy (some F.zeff) (some F.rad)) == okF (allredRochow (some F.zeff) (some F.rad))) = false := by
  native_decide

/-- Li–Xue's docstring documents the arguments `charge, radius, valence_pqn`;
the signature is `ionization_energy, radius, valence_pqn`. -/
def liXueDocumentedArgs : List String := ["charge", "radius", "valence_pqn"]
def liXueSignatureArgs : List String := ["ionization_energy", "radius", "valence_pqn"]
theorem li_xue_docstring_arguments_wrong : liXueDocumentedArgs ≠ liXueSignatureArgs := by decide

/-! ### Sanderson returns an array for most elements (EN-002, upstream #290) -/

/-- `fetch_by_group(["atomic_number", "covalent_radius_pyykko"], 18)`: He, Ne, Ar,
Kr, Xe, Rn, Og. -/
def nobleRows : List (Int × Option Float) :=
  [(2, some 46.0), (10, some 67.0), (18, some 96.0), (36, some 117.0),
   (54, some 131.0), (86, some 142.0), (118, some 157.0)]

def sandersonKind (z : Int) : Option (Option NumKind) :=
  match enSanderson z (some 100.0) nobleRows with
  | .ok (k, _) => some k
  | .error _ => none

/-- Textbook: Sanderson's electronegativity is a number.  REFUTED: for every Z from
2 to 118 the library returns a 1-element array. -/
theorem sanderson_inside_noble_range_is_array :
    (List.range' 2 117).all (fun z => sandersonKind (Int.ofNat z) == some (some .array1)) = true := by
  native_decide

/-- Only hydrogen (below He, so extrapolated) gets a scalar, so the return type
depends on the element. -/
theorem sanderson_hydrogen_is_scalar : sandersonKind 1 == some (some .scalar) := by native_decide

/-- The value itself is right: fluorine `(64.375 / 64)³ ≈ 1.0177`, hidden in an array. -/
theorem sanderson_fluorine_value :
    (match enSanderson 9 (some 64.0) nobleRows with
      | .ok (_, v) => close v (Spec.sanderson 64.375 64.0)
      | .error _ => false) = true := by native_decide

/-! ### Failure modes that are documented behaviour -/

/-- Zero hardness makes `softness` raise `ZeroDivisionError` rather than return `inf`. -/
theorem softness_zero_hardness_raises :
    raises (softness [(1, some 5.0)] (some 5.0) 0) .zeroDivision = true := by native_decide

/-- A negative charge is rejected. -/
theorem hardness_negative_charge_raises :
    raises (hardness (ieOf C) (some C.ea) (-1)) .valueError = true := by native_decide

/-- Zhang's table stops at n = 7: any other `n` gives `None`, so `li_xue` fails
with `TypeError`. -/
theorem li_xue_missing_n_raises :
    raises (liXue (some 10.0) (some 100.0) 8) .typeError = true := by native_decide

/-- Nagle with zero polarizability raises. -/
theorem nagle_zero_polarizability_raises : raises (nagle 4 0.0) .zeroDivision = true := by
  native_decide

/-- A negative radicand silently gives `nan` (NumPy), while Cottrell–Sutton's
plain-float division raises on zero radius. -/
theorem sqrt_negative_is_nan_and_zero_radius_raises :
    (match okF (cottrellSutton (some (-1.0)) (some 2.0)) with | some v => v.isNaN | none => false) = true
    ∧ raises (cottrellSutton (some 1.0) (some 0.0)) .zeroDivision = true := by native_decide

/-- `electronegativity_martynov_batsanov` returns `None` when any energy is `0.0`
(falsy in Python's `all`), not only when one is missing. -/
theorem martynov_zero_energy_is_none :
    enMartynovBatsanov [(1, some 5.0), (2, some 0.0)] 2 == none := by native_decide

/-! ### Units: stored `PropertyMetadata` unit against the formula (EN-005)

A unit is an exponent vector (times 6, so square and cube roots stay integral)
over `e`, `pm`, `eV`, `bohr`. -/
structure Dim where
  e : Int
  pm : Int
  ev : Int
  bohr : Int
  deriving DecidableEq

namespace Dim
def mul (a b : Dim) : Dim := ⟨a.e + b.e, a.pm + b.pm, a.ev + b.ev, a.bohr + b.bohr⟩
def inv (a : Dim) : Dim := ⟨-a.e, -a.pm, -a.ev, -a.bohr⟩
def div (a b : Dim) : Dim := mul a (inv b)
def root (k : Int) (a : Dim) : Dim := ⟨a.e / k, a.pm / k, a.ev / k, a.bohr / k⟩
def e1 : Dim := ⟨6, 0, 0, 0⟩
def pm1 : Dim := ⟨0, 6, 0, 0⟩
def ev1 : Dim := ⟨0, 0, 6, 0⟩
def bohr1 : Dim := ⟨0, 0, 0, 6⟩
end Dim

open Dim
/-- Dimension of each formula's result, derived from its inputs
(`Z_eff` in `e`, radii in `pm`, energies in `eV`, polarizability in `bohr³`). -/
def dimAllredRochow : Dim := div e1 (mul pm1 pm1)
def dimCottrellSutton : Dim := root 2 (div e1 pm1)
def dimGordy : Dim := div e1 pm1
def dimLiXue : Dim := div ⟨0, 0, 0, 0⟩ pm1      -- 100 / r, the rest is dimensionless
def dimMartynov : Dim := root 2 ev1
def dimNagle : Dim := root 3 (div ⟨0, 0, 0, 0⟩ (mul bohr1 (mul bohr1 bohr1)))

/-- Units stored in `PropertyMetadata` (`UNIT_CACHE`), transcribed: `e^2/pm^2`,
`e^0.5/pm^0.5`, `e/pm`, `1/pm`, `eV^0.5`, `1/bohr`. -/
def storedAllredRochow : Dim := div (mul e1 e1) (mul pm1 pm1)
def storedCottrellSutton : Dim := ⟨3, -3, 0, 0⟩
def storedGordy : Dim := div e1 pm1
def storedLiXue : Dim := div ⟨0,0,0,0⟩ pm1
def storedMartynov : Dim := ⟨0, 0, 3, 0⟩
def storedNagle : Dim := div ⟨0,0,0,0⟩ bohr1

/-- REFUTED (units): `Z_eff / r²` is `e/pm²`, but the library stores `e^2/pm^2`. -/
theorem allred_rochow_unit_wrong : storedAllredRochow ≠ dimAllredRochow := by decide

/-- The other stored units match their formulas. -/
theorem other_stored_units_match :
    storedCottrellSutton = dimCottrellSutton ∧ storedGordy = dimGordy
    ∧ storedLiXue = dimLiXue ∧ storedMartynov = dimMartynov ∧ storedNagle = dimNagle := by decide

end MendeleevLean.Electronegativity
