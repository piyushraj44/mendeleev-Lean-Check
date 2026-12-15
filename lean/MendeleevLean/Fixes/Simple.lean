import MendeleevLean.Element.Props
import MendeleevLean.Ion.Props
/-! Models of the three simple fixes (branch `fix` of mendeleev, on top of b30426e) and
proofs that the fixed code meets the existing specs.  "Before" is the unfixed model and
its refutation theorems (in `Element/Props.lean` and `Ion/Props.lean`); "after" is here.

* en-stored-scales-not-callable: commit f66df6d, mendeleev/models.py:715,718,723
* inchi-prefix-typo:             commit c0617a6, mendeleev/models.py:410
* ion-anion-name:                commit 0ec76d6, mendeleev/ion.py:57 -/
namespace MendeleevLean.Fixes.Simple
open MendeleevLean.Element MendeleevLean.Element.Spec MendeleevLean.Element.Data
open MendeleevLean.Element.Props

/-! ## Fix 1: stored scales become callables (models.py:715,718,723)

```
"gunnarsson-lundqvist": lambda: self.en_gunnarsson_lundqvist,
"miedema": lambda: self.en_miedema,
"robles-bartolotti": lambda: self.en_robles_bartolotti,
```
Calling the lambda returns the stored float or `None`; it cannot raise. -/

/-- The dict value after the fix: a stored attribute `v` is wrapped in a lambda. -/
def fixEntry : Entry → Entry
  | .stored none => .method (.ok .none)
  | .stored (some x) => .method (.ok (.num x))
  | e => e

/-- The `scales` dict of one element in the patched code. -/
def fixedTable (e : ElemRec) : String → Entry := fun n => fixEntry (tableOf e n)

/-- Generic: whatever a stored attribute holds, the fixed lookup returns it
(this is the old `scale_stored_typeerror` turned around). -/
theorem fixed_stored_returns (t : String → Entry) (n : String) (v : Option Float)
    (hne : n.isEmpty = false) (hn : scaleNames.contains n = true) (h : t n = .stored v) :
    electronegativity (fun m => fixEntry (t m)) (some n) =
      .ok (match v with | some x => .num x | none => .none) := by
  have hn' : n ∈ scaleNames := by simpa using hn
  cases v <;> simp [electronegativity, scales, hne, hn', h, fixEntry]

/-- The three scales that were stored floats. -/
def fixedScales : List String := ["miedema", "gunnarsson-lundqvist", "robles-bartolotti"]

/-- After: every one of the three returns a number or `None` for all 118 elements. -/
theorem fixed_three_scales_ok :
    elements.all (fun e => fixedScales.all (scaleGivesNumberOrNone (fixedTable e))) = true := by
  decide +kernel

/-- After: the number of elements where a name does not give a number or `None`. -/
def fixedBadCount (n : String) : Nat :=
  (elements.filter fun e => !scaleGivesNumberOrNone (fixedTable e) n).length

theorem fixed_bad_count_miedema : fixedBadCount "miedema" = 0 := by decide +kernel
theorem fixed_bad_count_gunnarsson : fixedBadCount "gunnarsson-lundqvist" = 0 := by decide +kernel
theorem fixed_bad_count_robles : fixedBadCount "robles-bartolotti" = 0 := by decide +kernel

/-- The other twelve names are not touched by the fix: ten were already fine, while
`li-xue` (returns a dict) and `sanderson` are other bugs, left alone. -/
theorem fixed_ten_scales_ok :
    ["allen", "allred-rochow", "cottrell-sutton", "ghosh", "gordy", "martynov-batsanov", "mullay",
     "mulliken", "nagle", "pauling"].all
      (fun n => fixedBadCount n == 0) = true := by
  native_decide

theorem fixed_li_xue_still_bad : fixedBadCount "li-xue" = 118 := by decide +kernel
theorem fixed_sanderson_still_bad : fixedBadCount "sanderson" = 117 := by decide +kernel

/-- Before wrong, after right, for Fe: the stored scale gave `TypeError`, now it gives
a number or `None`. -/
theorem scales_before_after :
    (elements.all fun e => fixedScales.all fun n =>
        electronegativity (tableOf e) (some n) matches .error "TypeError") = true ∧
    (elements.all fun e => fixedScales.all fun n =>
        scaleGivesNumberOrNone (fixedTable e) n) = true := by
  refine ⟨?_, fixed_three_scales_ok⟩
  decide +kernel

/-! ## Fix 2: InChI prefix (models.py:410) `return f"InChI=1S/{self.symbol}"` -/

def fixedInchi (symbol : String) : String := "InChI=1S/" ++ symbol

/-- `nist_webbook_url` (models.py:486-490) built from the fixed string. -/
def fixedNistUrl (symbol : String) : String :=
  "https://webbook.nist.gov/cgi/inchi/" ++ quote (fixedInchi symbol)

/-- After: the prefix is exactly `InChI=1S/` for all 118 symbols. -/
theorem fixed_inchi_prefix_all :
    elements.all (fun e => (fixedInchi e.symbol).startsWith "InChI=1S/") = true := by
  decide +kernel

/-- The same for every symbol, not just the 118. -/
theorem fixed_inchi_eq (s : String) : fixedInchi s = "InChI=1S/" ++ s := rfl

theorem fe_fixed_inchi : fixedInchi "Fe" = "InChI=1S/Fe" := by decide
theorem fe_fixed_nist_url :
    fixedNistUrl "Fe" = "https://webbook.nist.gov/cgi/inchi/InChI%3D1S/Fe" := by native_decide

/-- Before wrong, after right. -/
theorem inchi_before_after :
    (elements.all fun e => !inchiPrefixOk e.symbol) = true ∧
    (elements.all fun e => (fixedInchi e.symbol).startsWith "InChI=1S/") = true :=
  ⟨inchi_wrong_for_all, fixed_inchi_prefix_all⟩

/-! ## Fix 3: anion name (ion.py:57) `f"{name} {abs(self.charge)}{sign} ion"` -/

open MendeleevLean.Ion in
/-- ion.py:55-58 after the fix: the magnitude of the charge, then the sign. -/
def fixedName (i : Ion) : String :=
  let sign := if i.q > 0 then "+" else "-"
  s!"{i.el.name} {i.q.natAbs}{sign} ion"

open MendeleevLean.Ion in
/-- After: the fixed name meets `SpecName` for every ion (every element, every charge,
both signs). -/
theorem fixed_name_spec : ∀ i : Ion, fixedName i = specName i := fun _ => rfl

open MendeleevLean.Ion in
theorem cation_unchanged (i : Ion) (h : 0 < i.q) : fixedName i = i.name := by
  have h1 := name_cation_spec i h
  rw [h1]; rfl

open MendeleevLean.Ion in
theorem cl_anion_fixed :
    okIs ((Ion.mk? chlorine (-1)).map fixedName) "Chlorine 1- ion" = true := by decide

open MendeleevLean.Ion in
/-- An element with the data the name needs, for each of the 118 (the exported data has
no element names, the symbol stands in; the general theorem above does not care). -/
def elemOf (e : ElemRec) : ElemData :=
  { z := e.z, name := e.symbol, symbol := e.symbol, ionenergies := [], radii := [] }

open MendeleevLean.Ion in
/-- All 118 elements and every charge from -12 to Z (except 0): the ion is accepted and its
name equals the spec name. -/
theorem fixed_name_all_elements_range :
    elements.all (fun e =>
      ((List.range (e.z + 13)).map (fun k : Nat => (k : Int) - 12)).all fun q =>
        q == 0 || (match Ion.mk? (elemOf e) q with
          | .ok i => fixedName i == specName i
          | .error _ => false)) = true := by
  decide +kernel

open MendeleevLean.Ion in
/-- Before wrong, after right. -/
theorem name_before_after :
    ¬ SpecName ∧ (∀ i : Ion, fixedName i = specName i) :=
  ⟨ion_anion_name_bug, fixed_name_spec⟩

end MendeleevLean.Fixes.Simple
