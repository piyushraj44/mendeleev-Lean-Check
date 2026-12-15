import MendeleevLean.Ion.Spec
/-! Claims about `Ion` and the formatting helpers.

PROVED: what the code does and meets.  REFUTED: `theorem ..._bug : ¬ Spec...`
with a concrete counterexample, i.e. where the code departs from `Spec.lean`.

Counterexamples that involve `Float.log10` use `native_decide` (the kernel cannot
evaluate Float); everything else is proved by `decide`/`simp`/`rfl`. -/
namespace MendeleevLean.Ion

/-- Chlorine as mendeleev stores it (energies are placeholders: no theorem reads them). -/
def chlorine : ElemData where
  z := 17
  name := "Chlorine"
  symbol := "Cl"
  ionenergies := [(1, 12.9), (2, 23.8), (3, 39.8), (4, 53.5), (5, 67.8), (6, 96.9), (7, 114.2),
    (8, 348.3), (9, 400.1), (10, 455.6), (11, 529.3), (12, 591.99), (13, 656.7), (14, 749.8),
    (15, 809.2), (16, 3658.0), (17, 3946.3)]
  radii := [⟨-1, 181.0, false⟩, ⟨5, 26.0, false⟩, ⟨7, 27.0, true⟩, ⟨7, 41.0, false⟩]

/-- Hydrogen: a single ionization energy. -/
def hydrogen : ElemData where
  z := 1
  name := "Hydrogen"
  symbol := "H"
  ionenergies := [(1, 13.6)]
  radii := []

/-! ### Proved: the code's behaviour -/

/-- ion.py:33 `q == 0` is a ValueError. -/
theorem mk_zero (el : ElemData) : Ion.mk? el 0 = .error "ValueError" := by
  simp [Ion.mk?]

/-- ion.py:35 `q > Z` is a ValueError. -/
theorem mk_above_Z (el : ElemData) (v : Int) (h : (el.z : Int) < v) :
    Ion.mk? el v = .error "ValueError" := by
  have : v ≠ 0 := by omega
  simp [Ion.mk?, this, h]

/-- Every other charge is accepted: there is no lower bound. -/
theorem mk_accepts_all_else (el : ElemData) (v : Int) (h0 : v ≠ 0) (h : v ≤ el.z) :
    Ion.mk? el v = .ok ⟨el, v⟩ := by
  simp [Ion.mk?, h0, h]

/-- ion.py:53 `electrons = Z - q`. -/
theorem electrons_eq (i : Ion) : i.electrons = (i.el.z : Int) - i.q := rfl

/-- ion.py:57-58: for a positive charge the name is "<element> <q>+ ion". -/
theorem name_cation (i : Ion) (h : 0 < i.q) :
    i.name = i.el.name ++ " " ++ toString i.q ++ "+" ++ " ion" := by
  unfold Ion.name; simp only [h, ↓reduceIte]; rfl

/-- The cation name agrees with the spec. -/
theorem name_cation_spec (i : Ion) (h : 0 < i.q) : i.name = specName i := by
  obtain ⟨n, hn⟩ := Int.eq_ofNat_of_zero_le (Int.le_of_lt h)
  unfold Ion.name specName; simp only [h, ↓reduceIte]; rw [hn]; rfl

/-- `ie` is the lookup of key q+1 and `ea` of key q. -/
theorem ie_is_lookup (i : Ion) : i.ie = lookup i.el.ionenergies (i.q + 1) := rfl
theorem ea_is_lookup (i : Ion) : i.ea = lookup i.el.ionenergies i.q := rfl

/-- Cl⁻ in the model: accepted. -/
theorem chloride_accepted : (Ion.mk? chlorine (-1)).isOk = true := by decide

/-- A sample of the Python behaviour that matches the spec. -/
theorem cation_names : okIs ((Ion.mk? chlorine 1).map (·.name)) "Chlorine 1+ ion" = true := by decide

/-- The unicode symbol of Cl⁻ and Mg²⁺ style charges. -/
theorem unicode_sample :
    okIs ((Ion.mk? chlorine (-1)).map (·.unicodeSymbol)) "Cl⁻" = true ∧
    okIs ((Ion.mk? chlorine 3).map (·.unicodeSymbol)) "Cl³⁺" = true := by decide

/-- An empty radius list has no mean: `statistics.mean([])` raises. -/
theorem mean_empty : meanFloat [] = none := rfl

/-! ### Proved: `oxides` strings come from `coeffs` and are balanced -/

/-- For every oxidation state 1..20 the pair from `coeffs` balances O²⁻:
x·a = 2·y. -/
theorem oxide_coeffs_balanced :
    (List.range' 1 20).all (fun a => match Utils.coeffs a with
      | some (x, y) => x * a == y * 2
      | none => false) = true := by decide

/-- The exact oxide strings for states +1..+8 (a coefficient of 1 is dropped). -/
theorem oxide_strings :
    oxides "X" [1, 2, 3, 4, 5, 6, 7, 8] = ["X2O", "XO", "X2O3", "XO2", "X2O5", "XO3", "X2O7", "XO4"] := by
  decide

/-- Non-positive oxidation states give no oxide. -/
theorem oxides_nonpositive : oxides "X" [0, -1, -2, -7] = [] := by decide

/-! ### Refuted: code differs from the spec -/

/-- BUG ion-anion-name: Cl⁻ is named "Chlorine -1- ion". -/
theorem ion_anion_name : okIs ((Ion.mk? chlorine (-1)).map (·.name)) "Chlorine -1- ion" = true := by decide

theorem ion_anion_name_bug : ¬ SpecName := by
  intro h
  have := h ⟨chlorine, -1⟩
  revert this
  decide

/-- BUG ion-no-lower-charge-bound: Cl with q = -50 is accepted and has 67 electrons. -/
theorem ion_minus50 : okIs ((Ion.mk? chlorine (-50)).map (·.electrons)) 67 = true := by decide

theorem ion_no_lower_bound_bug : ¬ SpecCharge := by
  intro h
  have := h chlorine (-50) (by decide)
  simp [SensibleCharge, minCharge] at this

theorem ion_electrons_bug : ¬ SpecElectrons := by
  intro h
  have := h chlorine (-50) ⟨chlorine, -50⟩ (by simp [Ion.mk?, chlorine])
  simp [Ion.electrons, chlorine] at this

/-- BUG ion-anion-ie-keyerror: `Ion("Cl", -1).ie` indexes degree 0, `.ea` degree -1. -/
theorem ion_anion_ie : failsWith (Ion.ie ⟨chlorine, -1⟩) "KeyError" = true := by decide
theorem ion_anion_ea : failsWith (Ion.ea ⟨chlorine, -1⟩) "KeyError" = true := by decide

/-- General form: with any data whose keys are all ≥ 1, an anion's `ie` is a KeyError. -/
theorem anion_ie_keyerror (el : ElemData) (h : ∀ p ∈ el.ionenergies, 1 ≤ p.1) :
    (Ion.ie ⟨el, -1⟩) = .error "KeyError" := by
  have : el.ionenergies.find? (·.1 == 0) = none := by
    rw [List.find?_eq_none]
    intro p hp
    have := h p hp
    simp
    omega
  simp [Ion.ie, lookup, this]

theorem ion_ie_anion_bug : ¬ SpecIeNoKeyError := by
  intro h
  have := h ⟨chlorine, -1⟩
  revert this; decide

theorem ion_ea_anion_bug : ¬ SpecEaNoKeyError := by
  intro h
  have := h ⟨chlorine, -1⟩
  revert this; decide

/-- BUG ion-fully-ionized-ie-keyerror: `Ion("H", 1).ie` looks up key 2. -/
theorem ion_hydrogen_ie : failsWith (Ion.ie ⟨hydrogen, 1⟩) "KeyError" = true := by decide

theorem ion_ie_fully_ionized_bug : ¬ SpecIeNoKeyError := by
  intro h
  have := h ⟨hydrogen, 1⟩
  revert this; decide

/-- BUG ion-ionic-potential-no-radii: Cl⁺ (no radius data) raises StatisticsError. -/
theorem ion_potential_empty :
    failsWith (Ion.ionicPotential ⟨chlorine, 1⟩) "StatisticsError" = true := by decide

theorem ion_potential_bug : ¬ SpecPotentialDefined := by
  intro h
  have := h ⟨chlorine, 1⟩
  revert this; decide

/-- BUG with-uncertainty-large-uncertainty: `with_uncertainty(1234.0, 12.0)` has
digits = -1 and "{:.-1f}" is a ValueError. -/
theorem wu_large_uncertainty :
    failsWith (withUncertainty (some 1234.0) (some 12.0)) "ValueError" = true := by
  native_decide

theorem wu_positive_bug : ¬ SpecWuPositive := by
  intro h
  have := h 1234.0 12.0 5 (by native_decide) (by native_decide)
  revert this
  native_decide

/-- Mechanism: any negative precision with a present value is a ValueError. -/
theorem fmtPrec_negative (x : Float) (d : Int) (h : d < 0) :
    fmtPrec (some x) d = .error "ValueError" := by
  simp [fmtPrec, h]

/-- BUG with-uncertainty-none-value: `with_uncertainty(None, 0.1)` is a TypeError. -/
theorem wu_none_value :
    failsWith (withUncertainty none (some 0.1)) "TypeError" = true := by native_decide

theorem wu_missing_bug : ¬ SpecWuMissing := by
  intro h
  have := h (some 0.1) 5
  revert this
  native_decide

/-- BUG with-uncertainty-denormal-overflow: the smallest positive double overflows
`10 ** 324` on its way to a float. -/
theorem wu_denormal :
    failsWith (withUncertainty (some 1.5) (some 5e-324)) "OverflowError" = true := by
  native_decide

theorem wu_denormal_bug : ¬ SpecWuPositive := by
  intro h
  have := h 1.5 5e-324 5 (by native_decide) (by native_decide)
  revert this
  native_decide

/-- Sanity: ordinary inputs work as documented. -/
theorem wu_ok : okIs (withUncertainty (some 1.5) (some 0.1)) "1.5(1)" = true := by native_decide

/-- BUG mass-str-large-uncertainty: u = 12 gives |floor(log10 12)| = 1 decimal, the
spec says 0. -/
theorem mass_large_uncertainty : okIs (massStr (some 1.5) (some 12.0) false) "1.5" = true := by
  native_decide

theorem mass_decimals_spec : specMassDecimals 12.0 = 0 := by native_decide

/-- The code's string differs from the one with the spec's number of decimals. -/
theorem mass_str_bug :
    okIs (massStr (some 1.5) (some 12.0) false) (fmtFixed 1.5 (specMassDecimals 12.0)) = false := by
  native_decide

end MendeleevLean.Ion
