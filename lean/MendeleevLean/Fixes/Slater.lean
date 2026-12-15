import MendeleevLean.Econf.Props
/-! The fix for `econf-slater-nf-screens-nd`: a Lean model of the PATCHED `slater_screening`
(mendeleev branch `fix`, commit e307d7c on top of b30426e) and proofs that it matches Slater (1930).

Only the `d`/`f` branch changes. Patched file `mendeleev/econf.py`:
```
362  left = ("s", "p") if o == "d" else ("s", "p", "d")
363  n1 = sum(float(v) for k, v in self.conf.items() if k[0] == n and k[1] in left)
```
(before: `... if k[0] == n and k[1] != o`, which also counted `nf` for `nd`). -/
namespace MendeleevLean.Econf.Fixes

/-- econf.py:362 `left`: the same-`n` subshells that lie to the left of `o` in Slater's
grouping. -/
def slaterLeft (o : String) : List String := if o == "d" then ["s", "p"] else ["s", "p", "d"]

/-- Patched econf.py:326-366 `slater_screening`. Same as `Econf.slaterScreening`, except that
`n1` (econf.py:363-365) keeps only the letters in `left`. Float operations and their order are
unchanged. -/
def slaterScreeningFixed (c : Conf) (n : Int) (o : String) (alle : Bool := false) : Py Float :=
  let ne : Int := if alle then 0 else 1
  let coeff : Float := if n == 1 then 0.3 else 0.35
  let isum (f : Key × Nat → Bool) : Int := (c.filter f).foldl (fun a p => a + p.2) 0
  let fsum (f : Key × Nat → Bool) (w : Nat → Float) : Float :=
    pySumF ((c.filter f).map fun p => w p.2)
  let n0 (p : Key × Nat) : Int := p.1.1
  if o == "s" || o == "p" then
    let vale := Float.ofInt (isum (fun p => n0 p == n && (p.1.2 == "s" || p.1.2 == "p")) - ne)
    let n1 := fsum (fun p => n0 p == n - 1) (fun v => Float.ofNat v * 0.85)
    let n2 := fsum (fun p => 1 ≤ n0 p && n0 p < n - 1) Float.ofNat
    .ok (n1 + n2 + vale * coeff)
  else if o == "d" || o == "f" then
    let vale := Float.ofInt (isum (fun p => n0 p == n && p.1.2 == o) - ne)
    let n1 := fsum (fun p => n0 p == n && (slaterLeft o).contains p.1.2) Float.ofNat
    let n2 := fsum (fun p => 1 ≤ n0 p && n0 p < n) Float.ofNat
    .ok (n1 + n2 + vale * coeff)
  else .error "ValueError"

/-! ## The 118 real configurations -/

/-- `str(mendeleev.element(z).econf)` for Z = 1..118 (patched mendeleev, same strings as b30426e). -/
def realConfs : List String :=
  [
  "1s",
  "1s2",
  "[He] 2s",
  "[He] 2s2",
  "[He] 2s2 2p",
  "[He] 2s2 2p2",
  "[He] 2s2 2p3",
  "[He] 2s2 2p4",
  "[He] 2s2 2p5",
  "[He] 2s2 2p6",
  "[Ne] 3s",
  "[Ne] 3s2",
  "[Ne] 3s2 3p",
  "[Ne] 3s2 3p2",
  "[Ne] 3s2 3p3",
  "[Ne] 3s2 3p4",
  "[Ne] 3s2 3p5",
  "[Ne] 3s2 3p6",
  "[Ar] 4s",
  "[Ar] 4s2",
  "[Ar] 3d 4s2",
  "[Ar] 3d2 4s2",
  "[Ar] 3d3 4s2",
  "[Ar] 3d5 4s",
  "[Ar] 3d5 4s2",
  "[Ar] 3d6 4s2",
  "[Ar] 3d7 4s2",
  "[Ar] 3d8 4s2",
  "[Ar] 3d10 4s",
  "[Ar] 3d10 4s2",
  "[Ar] 3d10 4s2 4p",
  "[Ar] 3d10 4s2 4p2",
  "[Ar] 3d10 4s2 4p3",
  "[Ar] 3d10 4s2 4p4",
  "[Ar] 3d10 4s2 4p5",
  "[Ar] 3d10 4s2 4p6",
  "[Kr] 5s",
  "[Kr] 5s2",
  "[Kr] 4d 5s2",
  "[Kr] 4d2 5s2",
  "[Kr] 4d4 5s",
  "[Kr] 4d5 5s",
  "[Kr] 4d5 5s2",
  "[Kr] 4d7 5s",
  "[Kr] 4d8 5s",
  "[Kr] 4d10",
  "[Kr] 4d10 5s",
  "[Kr] 4d10 5s2",
  "[Kr] 4d10 5s2 5p",
  "[Kr] 4d10 5s2 5p2",
  "[Kr] 4d10 5s2 5p3",
  "[Kr] 4d10 5s2 5p4",
  "[Kr] 4d10 5s2 5p5",
  "[Kr] 4d10 5s2 5p6",
  "[Xe] 6s",
  "[Xe] 6s2",
  "[Xe] 5d 6s2",
  "[Xe] 4f 5d 6s2",
  "[Xe] 4f3 6s2",
  "[Xe] 4f4 6s2",
  "[Xe] 4f5 6s2",
  "[Xe] 4f6 6s2",
  "[Xe] 4f7 6s2",
  "[Xe] 4f7 5d 6s2",
  "[Xe] 4f9 6s2",
  "[Xe] 4f10 6s2",
  "[Xe] 4f11 6s2",
  "[Xe] 4f12 6s2",
  "[Xe] 4f13 6s2",
  "[Xe] 4f14 6s2",
  "[Xe] 4f14 5d 6s2",
  "[Xe] 4f14 5d2 6s2",
  "[Xe] 4f14 5d3 6s2",
  "[Xe] 4f14 5d4 6s2",
  "[Xe] 4f14 5d5 6s2",
  "[Xe] 4f14 5d6 6s2",
  "[Xe] 4f14 5d7 6s2",
  "[Xe] 4f14 5d9 6s",
  "[Xe] 4f14 5d10 6s",
  "[Xe] 4f14 5d10 6s2",
  "[Xe] 4f14 5d10 6s2 6p",
  "[Xe] 4f14 5d10 6s2 6p2",
  "[Xe] 4f14 5d10 6s2 6p3",
  "[Xe] 4f14 5d10 6s2 6p4",
  "[Xe] 4f14 5d10 6s2 6p5",
  "[Xe] 4f14 5d10 6s2 6p6",
  "[Rn] 7s",
  "[Rn] 7s2",
  "[Rn] 6d 7s2",
  "[Rn] 6d2 7s2",
  "[Rn] 5f2 6d 7s2",
  "[Rn] 5f3 6d 7s2",
  "[Rn] 5f4 6d 7s2",
  "[Rn] 5f6 7s2",
  "[Rn] 5f7 7s2",
  "[Rn] 5f7 6d 7s2",
  "[Rn] 5f9 7s2",
  "[Rn] 5f10 7s2",
  "[Rn] 5f11 7s2",
  "[Rn] 5f12 7s2",
  "[Rn] 5f13 7s2",
  "[Rn] 5f14 7s2",
  "[Rn] 5f14 7s2 7p1",
  "[Rn] 5f14 6d2 7s2",
  "[Rn] 5f14 6d3 7s2",
  "[Rn] 5f14 6d4 7s2",
  "[Rn] 5f14 6d5 7s2",
  "[Rn] 5f14 6d6 7s2",
  "[Rn] 5f14 6d7 7s2",
  "[Rn] 5f14 6d9 7s1",
  "[Rn] 5f14 6d10 7s1",
  "[Rn] 5f14 6d10 7s2",
  "[Rn] 5f14 6d10 7s2 7p1",
  "[Rn] 5f14 6d10 7s2 7p2",
  "[Rn] 5f14 6d10 7s2 7p3",
  "[Rn] 5f14 6d10 7s2 7p4",
  "[Rn] 5f14 6d10 7s2 7p5",
  "[Rn] 5f14 6d10 7s2 7p6"]

def realParsed : List Conf := realConfs.map fun s => (parse s).toOption.getD []

theorem real_count : realConfs.length = 118 ∧ realParsed.all (fun c => !c.isEmpty) = true := by
  native_decide

theorem real_all_parse : realConfs.all (fun s => (parse s).toOption.isSome) = true := by
  native_decide

/-- **Fixed code = Slater, for every real element.** For all 118 configurations, every
`n` in 1..7, every subshell letter `s p d f`, and both `alle` settings, the patched float
result rounds to Slater's hundredths value from `Spec.lean`. -/
theorem fixed_matches_spec_all_real :
    realParsed.all (fun c => (List.range 7).all fun i => ["s", "p", "d", "f"].all fun o =>
      [false, true].all fun alle =>
        ((slaterScreeningFixed c ((i + 1 : Nat) : Int) o alle).toOption.map
          (agrees · (specScreening c (i + 1) o alle))) == some true) = true := by
  native_decide

/-- Control: the unpatched model disagrees with Slater on some real (element, n, subshell). -/
theorem unfixed_differs_somewhere_real :
    realParsed.any (fun c => (List.range 7).any fun i => ["d", "f"].any fun o =>
      ((slaterScreening c ((i + 1 : Nat) : Int) o false).toOption.map
          (agrees · (specScreening c (i + 1) o false))) == some false) = true := by
  native_decide

/-- Number of (element, n in 1..7, o in d f) with `alle = false` where the unpatched model
disagrees with Slater, and where the patched model does. Restricted to occupied subshells
this is the 89 of the bug record. -/
def countBad (f : Conf → Int → String → Py Float) : Nat :=
  (realParsed.map fun c => (List.range 7).foldl (fun a i => a +
    (["d", "f"].filter fun o =>
      c.any (fun p => p.1.1 == i + 1 && p.1.2 == o) &&
      (((f c ((i + 1 : Nat) : Int) o).toOption.map
          (agrees · (specScreening c (i + 1) o false))) == some false)).length) 0).foldl (· + ·) 0

theorem unfixed_bad_pairs : countBad (slaterScreening · · · false) = 89 := by native_decide
theorem fixed_bad_pairs : countBad (slaterScreeningFixed · · · false) = 0 := by native_decide

/-! ## Hafnium 4d -/

/-- After: Hf 4d screening is 39.15, so zeff = 72 - 39.15 = 32.85 (Slater). -/
theorem fixed_hf_4d :
    specScreening hafnium 4 "d" = 3915 ∧
    (slaterScreeningFixed hafnium 4 "d").toOption.map (agrees · 3915) = some true ∧
    (slaterScreeningFixed hafnium 4 "d").toOption.map (fun s => agrees (72 - s) 3285)
      = some true := by native_decide

/-- Before/after on the same input: the unpatched model gives 53.15 (zeff 18.85), wrong;
the patched model gives 39.15, right. Together with `slater_hf_4d_disagrees`. -/
theorem hf_4d_before_wrong_after_right :
    (slaterScreening hafnium 4 "d").toOption.map (agrees · (specScreening hafnium 4 "d"))
        = some false ∧
    (slaterScreeningFixed hafnium 4 "d").toOption.map (agrees · (specScreening hafnium 4 "d"))
        = some true := by native_decide

/-- The test from the patch: `4f2 4g3` -> 4f screening 0.35 (before 3.35). -/
theorem fixed_4g_does_not_screen_4f :
    ((slaterScreeningFixed (parseD "3d10 4d2 4f2 4g3") 4 "f").toOption.map
      (agrees · 1235)) = some true := by native_decide

/-! ## General statement, for every configuration

The weights the patched code applies, as exact integers in hundredths (the float code adds
the same electron counts, only rounded to binary): 1.00 for the counted `n1` and `n2`
electrons, `coeff` for the same-subshell ones. -/

/-- Hundredths version of the patched `d`/`f` branch: `100 * n1 + 100 * n2 + coeff * vale`. -/
def fixedHundredths (c : Conf) (n : Nat) (o : String) (alle : Bool) : Int :=
  let ne : Int := if alle then 0 else 1
  let isum (f : Key × Nat → Bool) : Int := (c.filter f).foldl (fun a p => a + p.2) 0
  100 * isum (fun p => p.1.1 == n && (slaterLeft o).contains p.1.2)
    + 100 * isum (fun p => 1 ≤ p.1.1 && p.1.1 < n)
    + (if n == 1 then 30 else 35) * (isum (fun p => p.1.1 == n && p.1.2 == o) - ne)

/-- Plain recursive sum, easier to reason about than `foldl`. -/
def S : Conf → (Key × Nat → Int) → Int
  | [], _ => 0
  | p :: ps, f => f p + S ps f

theorem foldl_filter_S (g : Key × Nat → Bool) (f : Key × Nat → Int) :
    ∀ (c : Conf) (a : Int), (c.filter g).foldl (fun a p => a + f p) a
      = a + S c (fun p => if g p then f p else 0) := by
  intro c
  induction c with
  | nil => intro a; simp [S]
  | cons p ps ih =>
    intro a
    by_cases h : g p = true
    · simp [h, S, ih]; omega
    · simp [h, S, ih]

theorem S_congr (f g : Key × Nat → Int) :
    ∀ c : Conf, (∀ p ∈ c, f p = g p) → S c f = S c g := by
  intro c
  induction c with
  | nil => intro _; rfl
  | cons p ps ih =>
    intro h
    simp only [S]
    rw [h p (by simp), ih (fun q hq => h q (by simp [hq]))]

theorem S_add (f g : Key × Nat → Int) :
    ∀ c : Conf, S c (fun p => f p + g p) = S c f + S c g := by
  intro c
  induction c with
  | nil => simp [S]
  | cons p ps ih => simp only [S, ih]; omega

theorem S_mul (k : Int) (f : Key × Nat → Int) :
    ∀ c : Conf, S c (fun p => k * f p) = k * S c f := by
  intro c
  induction c with
  | nil => simp [S]
  | cons p ps ih => simp only [S, ih, Int.mul_add]

theorem cls_s : slaterClass "s" = 0 := by decide
theorem cls_p : slaterClass "p" = 0 := by decide
theorem cls_d : slaterClass "d" = 1 := by decide
theorem cls_f : slaterClass "f" = 2 := by decide
theorem cls_g : slaterClass "g" = 3 := by decide
theorem cls_h : slaterClass "h" = 4 := by decide
theorem cls_i : slaterClass "i" = 5 := by decide
theorem cls_j : slaterClass "j" = 6 := by decide
theorem cls_k : slaterClass "k" = 7 := by decide

/-- Per-electron weights: for every orbital letter `l`, `o` in {d, f} and `1 ≤ n`, the weight
Slater's spec gives an electron `(k, l)` (1.00 if its group is to the left of `(n, o)`, else 0,
and nothing for the target group itself) is the sum of the two weights the patched code uses
(`n1`: same shell, letter in `left`; `n2`: shells `1..n-1`). -/
theorem letter_facts (l o : String) (hl : l ∈ orbitals) (ho : o = "d" ∨ o = "f")
    (k n e : Nat) (hn : 1 ≤ n) :
    (if (1 ≤ k && !(k == n && slaterClass l == slaterClass o))
      then ((if groupLeft k (slaterClass l) n (slaterClass o) then 100 else 0 : Int) * e)
      else 0)
    = (if (k == n && (slaterLeft o).contains l) then (100 : Int) * e else 0)
      + (if (1 ≤ k && k < n) then (100 : Int) * e else 0) := by
  simp only [orbitals, List.mem_cons, List.not_mem_nil, or_false] at hl
  rcases hl with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;>
    rcases ho with rfl | rfl <;>
    simp only [cls_s, cls_p, cls_d, cls_f, cls_g, cls_h, cls_i, cls_j, cls_k, groupLeft,
      slaterLeft] <;>
    simp <;>
    rcases Nat.lt_trichotomy k n with h | h | h <;>
    by_cases h1 : 1 ≤ k <;>
    simp [h, h1, Nat.ne_of_lt, Nat.ne_of_gt, Nat.not_lt_of_le, Nat.le_of_lt] <;> omega

theorem same_group_iff (l o : String) (hl : l ∈ orbitals) (ho : o = "d" ∨ o = "f") :
    (slaterClass l == slaterClass o) = (l == o) := by
  simp only [orbitals, List.mem_cons, List.not_mem_nil, or_false] at hl
  rcases hl with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;>
  rcases ho with rfl | rfl <;> decide

/-- **General theorem.** For ANY configuration whose letters are real orbital letters, any
`n ≥ 1`, `o` = `d` or `f`, and either `alle`: the patched code's integer screening (every
electron counted at its weight, in hundredths) equals Slater's spec value. So the per-weight-class
electron counts of the patched code and of the spec coincide; the only gap left between the
Python floats and this statement is binary rounding, covered for all real elements by
`fixed_matches_spec_all_real`. -/
theorem fixed_eq_spec (c : Conf) (n : Nat) (o : String) (alle : Bool)
    (ho : o = "d" ∨ o = "f") (hn : 1 ≤ n) (hc : ∀ p ∈ c, p.1.2 ∈ orbitals) :
    fixedHundredths c n o alle = specScreening c n o alle := by
  have hcls : slaterClass o ≠ 0 := by rcases ho with rfl | rfl <;> decide
  have e1 : ∀ (g : Key × Nat → Bool), (c.filter g).foldl (fun (a : Int) p => a + (p.2 : Int)) 0
      = S c (fun p => if g p then (p.2 : Int) else 0) := by
    intro g; rw [foldl_filter_S g (fun p => (p.2 : Int)) c 0]; simp
  have e2 : (c.filter fun p => 1 ≤ p.1.1 && !(p.1.1 == n && slaterClass p.1.2 == slaterClass o)).foldl
      (fun (a : Int) p => a + (if groupLeft p.1.1 (slaterClass p.1.2) n (slaterClass o)
        then 100 else 0) * (p.2 : Int)) 0
      = 100 * S c (fun p => if (p.1.1 == n && (slaterLeft o).contains p.1.2) then (p.2 : Int) else 0)
        + 100 * S c (fun p => if (1 ≤ p.1.1 && p.1.1 < n) then (p.2 : Int) else 0) := by
    rw [foldl_filter_S _ (fun p => (if groupLeft p.1.1 (slaterClass p.1.2) n (slaterClass o)
        then 100 else 0) * (p.2 : Int)) c 0, ← S_mul, ← S_mul, ← S_add]
    simp only [Int.zero_add]
    apply S_congr
    intro p hp
    have := letter_facts p.1.2 o (hc p hp) ho p.1.1 n p.2 hn
    rw [this]
    repeat (first | split | omega)
  have e3 : S c (fun p => if (p.1.1 == n && slaterClass p.1.2 == slaterClass o) then (p.2 : Int) else 0)
      = S c (fun p => if (p.1.1 == n && p.1.2 == o) then (p.2 : Int) else 0) := by
    apply S_congr; intro p hp
    rw [same_group_iff p.1.2 o (hc p hp) ho]
  have h0 : (slaterClass o == 0) = false := by simpa using hcls
  unfold fixedHundredths specScreening
  simp only [h0, Bool.false_eq_true, ↓reduceIte]
  rw [e2, e1 (fun p => p.1.1 == n && (slaterLeft o).contains p.1.2),
    e1 (fun p => decide (1 ≤ p.1.1) && decide (p.1.1 < n)),
    e1 (fun p => p.1.1 == n && p.1.2 == o),
    e1 (fun p => p.1.1 == n && slaterClass p.1.2 == slaterClass o), e3]

end MendeleevLean.Econf.Fixes
