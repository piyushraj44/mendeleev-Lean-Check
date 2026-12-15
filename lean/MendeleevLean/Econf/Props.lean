import MendeleevLean.Econf.Spec
/-! Claims about `econf.py`, checked by Lean. Proved properties first, then refutations
(a concrete counterexample showing the code disagrees with the spec or crashes). -/
namespace MendeleevLean.Econf

/-- Parse a configuration string that is known to be valid (empty list on failure). -/
def parseD (s : String) : Conf := (parse s).toOption.getD []

/-- H, Fe, Cr, Zn and Hf, with the strings `mendeleev.element(Z).econf` gives. -/
def hydrogen : Conf := parseD "1s1"
def zinc : Conf := parseD "[Ar] 3d10 4s2"
def sodium : Conf := parseD "[Ne] 3s1"
def iron : Conf := parseD "[Ar] 3d6 4s2"
def chromium : Conf := parseD "[Ar] 3d5 4s1"
def hafnium : Conf := parseD "[Xe] 4f14 5d2 6s2"

/-! ## Parsing -/

theorem parse_core_expansion :
    (parse "[Xe] 4f14 5d2 6s2").map toStr =
      .ok "1s2 2s2 2p6 3s2 3p6 4s2 3d10 4p6 5s2 4d10 5p6 4f14 5d2 6s2" := by native_decide

/-- A missing occupation means one electron. -/
theorem parse_missing_occupation : (parse "1s 2s2").map toStr = .ok "1s1 2s2" := by native_decide

/-- A repeated subshell keeps its first position and takes the last value (`OrderedDict`). -/
theorem parse_duplicate_keeps_first_position :
    (parse "1s2 2s2 1s1").map toStr = .ok "1s1 2s2" := by native_decide

theorem parse_empty_is_index_error : parse "" = .error "IndexError" := by native_decide
theorem parse_unknown_core_is_key_error : parse "[Zz] 1s1" = .error "KeyError" := by native_decide

/-! ## Spin occupations (proved) -/

/-- For every subshell size and *every* occupation, alpha + beta is the electron count and
`unpaired = alpha - beta`. -/
theorem spin_conserves_electrons (ssd nele : Nat) :
    let r := spinNums ssd nele
    r.2.1 + r.2.2.1 = nele ∧ r.2.2.2 = r.2.1 - r.2.2.1 := by
  unfold spinNums
  by_cases h : nele = 2 * ssd
  · subst h; simp; omega
  · simp [h]; omega

/-- Hund's rule: for every `l ≤ 8` and every legal occupation `e ≤ 2 (2l+1)` the code gives
exactly the Hund's-rule filling. -/
theorem spin_matches_hund :
    ∀ l, l < 9 → ∀ e, e ≤ 2 * (2 * l + 1) → spinNums (2 * l + 1) e = hundSpec (2 * l + 1) e := by
  decide

/-- Iron has 4 unpaired electrons and chromium 6. -/
theorem unpaired_iron : unpairedElectrons iron = .ok 4 := by native_decide
theorem unpaired_chromium : unpairedElectrons chromium = .ok 6 := by native_decide

/-! ## Slater screening -/

/-- s/p electrons agree with Slater: Na 3s (zeff 2.20) and Zn 4s (zeff 3.15). -/
theorem slater_sp_sodium :
    (slaterScreening sodium 3 "s").toOption.map (agrees · (specScreening sodium 3 "s")) = some true
    ∧ specScreening sodium 3 "s" = 880 := by native_decide

theorem slater_sp_zinc :
    (slaterScreening zinc 4 "s").toOption.map (agrees · (specScreening zinc 4 "s")) = some true
    ∧ specScreening zinc 4 "s" = 2565 := by native_decide

/-- d electrons without an `nf` subshell agree too: Zn 3d (Slater: 0.35 * 9 + 18 = 21.15). -/
theorem slater_d_zinc :
    (slaterScreening zinc 3 "d").toOption.map (agrees · (specScreening zinc 3 "d")) = some true
    ∧ specScreening zinc 3 "d" = 2115 := by native_decide

/-- **Refutation (bug).** In hafnium the 4f electrons are not screening a 4d electron
(Slater puts the 4f group to the *right* of 4d), but the code counts the 14 of them at 1.00.
Slater screening of 4d is 39.15 (zeff 32.85); the code returns 53.15 (zeff 18.85). -/
theorem slater_hf_4d_disagrees :
    specScreening hafnium 4 "d" = 3915 ∧
    (slaterScreening hafnium 4 "d").toOption.map (agrees · 5315) = some true ∧
    (slaterScreening hafnium 4 "d").toOption.map (agrees · (specScreening hafnium 4 "d"))
      = some false := by native_decide

/-- The difference is exactly the 14 `4f` electrons. -/
theorem slater_hf_4d_extra_is_nf :
    (slaterScreening hafnium 4 "d").toOption.map (agrees · (specScreening hafnium 4 "d" + 1400))
      = some true := by native_decide

/-! ## Failures that should not happen -/

/-- **Refutation (bug).** `shell2int` iterates over the keys `(n, o)` and reads `x[2]`:
it raises `IndexError` for every non-empty configuration, hydrogen and hafnium included. -/
theorem shell2int_always_fails (k : Key) (v : Nat) (rest : Conf) (l : Nat)
    (h : getL k.2 = .ok l) : shell2int ((k, v) :: rest) = .error "IndexError" := by
  simp [shell2int, List.mapM_cons, h, bind, Except.bind, throw, throwThe, MonadExceptOf.throw]

theorem shell2int_hydrogen : shell2int hydrogen = .error "IndexError" := by native_decide
theorem shell2int_hafnium : shell2int hafnium = .error "IndexError" := by native_decide

/-- **Refutation (bug).** Hydrogen has no noble gas core, so `get_largest_core` returns
`None` and `get_valence` unpacks it: `TypeError`. The valence of H should be `1s1`. -/
theorem get_valence_no_core (c : Conf) (h : getLargestCore c = none) :
    getValence c = .error "TypeError" := by
  simp [getValence, h]

theorem get_valence_hydrogen : getValence hydrogen = .error "TypeError" := by native_decide

/-- Where a core exists, the valence is what is left, in Madelung order. -/
theorem get_valence_hafnium : (getValence hafnium).map toStr = .ok "6s2 4f14 5d2" := by
  native_decide

/-! ## Ionization -/

theorem ionize_hafnium : (ionize hafnium 3).map toStr =
    .ok "1s2 2s2 2p6 3s2 3p6 4s2 3d10 4p6 5s2 4d10 5p6 4f14 5d1" := by native_decide

theorem ionize_hydrogen_once : (ionize hydrogen 1).map toStr = .ok "" := by native_decide
/-- A bare proton cannot lose another electron. -/
theorem ionize_hydrogen_twice : ionize hydrogen 2 = .error "ValueError" := by native_decide

end MendeleevLean.Econf
