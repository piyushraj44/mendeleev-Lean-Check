import MendeleevLean.Econf.Model
/-! What the physics says `econf.py` should compute.

* Slater, J. C. (1930), *Atomic Shielding Constants*, Phys. Rev. 36, 57.
* Hund's rule of maximum multiplicity for spin occupations.

Screening is kept in **hundredths** as an exact integer (`35` means 0.35), so the spec has
no rounding of its own. -/
namespace MendeleevLean.Econf

/-- Slater's group class of an orbital letter: `s` and `p` share a group (class 0), then
`d` is 1, `f` is 2, `g` is 3, ... -/
def slaterClass (o : String) : Nat :=
  match orbitals.findIdx? (· == o) with
  | some i => if i ≤ 1 then 0 else i - 1
  | none => 0

/-- Slater's groups in order: `(1s)(2s,2p)(3s,3p)(3d)(4s,4p)(4d)(4f)(5s,5p)(5d)(5f)...`.
Group `(n, c)` lies strictly to the left of `(n', c')` iff `n < n'`, or `n = n'` and `c < c'`. -/
def groupLeft (n : Nat) (c : Nat) (n' : Nat) (c' : Nat) : Bool :=
  n < n' || (n == n' && c < c')

/-- Slater's screening constant of an electron in subshell `(n, o)` (in hundredths).

* Electrons in the same group count 0.35 each (0.30 within `1s`), not counting the
  electron itself (`alle = true` counts all of them, for an *extra* electron).
* For an `s`/`p` electron: shell `n-1` counts 0.85 each, shells `n-2` and lower count 1.00.
* For a `d`/`f` (or higher) electron: every electron in a group to its left counts 1.00.
* Groups to the right count nothing. -/
def specScreening (c : Conf) (n : Nat) (o : String) (alle : Bool := false) : Int :=
  let cls := slaterClass o
  let ne : Int := if alle then 0 else 1
  let sameGroup (p : Key × Nat) : Bool := p.1.1 == n && slaterClass p.1.2 == cls
  let same : Int := (c.filter sameGroup).foldl (fun (a : Int) p => a + (p.2 : Int)) 0 - ne
  let others : Int := (c.filter fun p => 1 ≤ p.1.1 && !sameGroup p).foldl
    (fun (a : Int) p =>
      let k := p.1.1
      let w : Int :=
        if cls == 0 then (if k + 1 == n then 85 else if k + 2 ≤ n then 100 else 0)
        else (if groupLeft k (slaterClass p.1.2) n cls then 100 else 0)
      a + w * (p.2 : Int)) 0
  others + (if n == 1 then 30 else 35) * same

/-- Does a float screening value equal the exact hundredths value? Floats are rounded to
the nearest hundredth first, since `0.35 * 9` is not exact in binary. -/
def agrees (x : Float) (hundredths : Int) : Bool :=
  (x * 100).round == Float.ofInt hundredths

/-- Hund's rule for one subshell of degeneracy `ssd` holding `e ≤ 2 * ssd` electrons: fill
every orbital with a spin-up (alpha) electron first, then pair up with spin-down (beta).
Returns `(pairs, alpha, beta, unpaired)`. -/
def hundSpec (ssd e : Nat) : Int × Int × Int × Int :=
  let alpha : Int := min e ssd
  let beta : Int := e - alpha
  (beta, alpha, beta, alpha - beta)

end MendeleevLean.Econf
