import MendeleevLean.Utils.Model
/-! Value formatting: mirrors of `with_uncertainty`, `Element.mass_str`, `Element.oxides`
(mendeleev/models.py at b30426e) plus the float helpers they need.

Python raises exceptions; here every function returns `Except String _` where the
`String` is the Python exception class name.

Python's float -> decimal formatting (`"{:.Nf}"`) is reproduced exactly with integer
arithmetic: a double is `m * 2^e`, so rounding to `N` places is a half-to-even integer
division.  `math.log10` and `10 ** negative` call the same C libm as Lean's
`Float.log10` / `Float.pow`, so those are used directly.  Not modelled: `float`
inputs for the ion charge (Python's `int(value)` truncation). -/
namespace MendeleevLean.Ion

/-- Split a finite double into (sign bit, mantissa, exponent): value = ±m * 2^e. -/
def decode (x : Float) : Bool × Nat × Int :=
  let b := x.toBits.toNat
  let ef := (b >>> 52) &&& 0x7FF
  let frac := b &&& (2 ^ 52 - 1)
  let neg := (b >>> 63) == 1
  if ef == 0 then (neg, frac, -1074) else (neg, frac + 2 ^ 52, (ef : Int) - 1075)

/-- `n / d` rounded half to even (Python's rounding in `"{:.Nf}"`). -/
def roundDiv (n d : Nat) : Nat :=
  let q := n / d
  let r2 := 2 * (n % d)
  if r2 > d then q + 1 else if r2 < d then q else if q % 2 == 1 then q + 1 else q

/-- Python `"{:.{dec}f}".format(x)` for a float `x`. -/
def fmtFixed (x : Float) (dec : Nat) : String :=
  if x.isNaN then "nan" else
  let (neg, m, e) := decode x
  let sgn := if neg then "-" else ""
  if x.isInf then sgn ++ "inf" else
  let r : Nat :=
    if e ≥ 0 then m * 2 ^ e.toNat * 10 ^ dec
    else roundDiv (m * 10 ^ dec) (2 ^ (-e).toNat)
  let s := toString r
  let s := if s.length < dec + 1 then "".pushn '0' (dec + 1 - s.length) ++ s else s
  let k := s.length - dec
  if dec == 0 then sgn ++ s
  else sgn ++ (String.ofList (s.toList.take k)) ++ "." ++ String.ofList (s.toList.drop k)

/-- The exactly rounded double nearest to `num / den` (`den > 0`), as Python's
`int / int` and `float(Fraction)` do.  Overflow and subnormals are not handled
(not reached by the tests). -/
def ratToFloat (num den : Nat) : Float :=
  if num == 0 then 0.0 else
  let s0 : Int := 53 - ((Nat.log2 num : Int) - (Nat.log2 den : Int))
  let scaled (s : Int) : Nat × Nat :=
    if s ≥ 0 then (num <<< s.toNat, den) else (num, den <<< (-s).toNat)
  let quo (s : Int) : Nat := (scaled s).1 / (scaled s).2
  -- make the quotient land in [2^52, 2^53)
  let s := if quo s0 ≥ 2 ^ 53 then s0 - 1 else if quo s0 < 2 ^ 52 then s0 + 1 else s0
  let (n', d') := scaled s
  let q := roundDiv n' d'
  Float.scaleB (Float.ofNat q) (-s)

/-- Exact value of a double as a signed (mantissa, exponent) pair. -/
def toSigned (x : Float) : Int × Int :=
  let (neg, m, e) := decode x
  ((if neg then -(m : Int) else (m : Int)), e)

/-- `statistics.mean` of floats: exact sum, one correctly rounded division.
`none` is `StatisticsError` (empty list). -/
def meanFloat (xs : List Float) : Option Float :=
  if xs.isEmpty then none else
  let ps := xs.map toSigned
  let emin := ps.foldl (fun a p => min a p.2) (ps.head!.2)
  let S : Int := ps.foldl (fun a p => a + p.1 * 2 ^ (p.2 - emin).toNat) 0
  let n := xs.length
  let (num, den) : Nat × Nat :=
    if emin ≥ 0 then (S.natAbs * 2 ^ emin.toNat, n) else (S.natAbs, n * 2 ^ (-emin).toNat)
  let r := ratToFloat num den
  some (if S < 0 then -r else r)

/-- `int(math.floor(x))` for a finite float of small magnitude. -/
def floorInt (x : Float) : Int :=
  let f := x.floor
  if f < 0 then -((-f).toUInt64.toNat : Int) else (f.toUInt64.toNat : Int)

/-- `"{0:.{1}f}".format(value, d)`.  A `None` value is a `TypeError` (checked before
the precision); a negative precision is a `ValueError`. -/
def fmtPrec (v : Option Float) (d : Int) : Except String String :=
  match v with
  | none => .error "TypeError"
  | some x => if d < 0 then .error "ValueError" else .ok (fmtFixed x d.toNat)

/-- models.py:1129-1144

```
if value is None and uncertainty is None: return "None"
if uncertainty is None or uncertainty == 0.0:
    return "{0:.{1}f}".format(value, digits)
digits = -int(math.floor(math.log10(uncertainty)))
return "{0:.{2}f}({1:.0f})".format(value, uncertainty * 10**digits, digits)
``` -/
def withUncertainty (value unc : Option Float) (digits : Int := 5) : Except String String := do
  if value.isNone && unc.isNone then return "None"
  match unc with
  | none => fmtPrec value digits
  | some u =>
    if u == 0.0 then fmtPrec value digits else
    -- math.log10: ValueError for u < 0 (and nan); inf survives log10, then
    -- math.floor(inf) is an OverflowError
    if u.isNaN || u < 0.0 then throw "ValueError"
    else if u.isInf then throw "OverflowError"
    else
      let d : Int := -(floorInt u.log10)
      -- 10**d: an exact int for d >= 0 (float conversion overflows at 10^309),
      -- a libm float power for d < 0
      let factor ← if d ≥ 0 then
          (if d ≥ 309 then throw "OverflowError" else pure (ratToFloat (10 ^ d.toNat) 1))
        else pure (Float.pow 10.0 (Float.ofInt d))
      let scaled := u * factor
      let vs ← fmtPrec value d
      return s!"{vs}({fmtFixed scaled 0})"

/-- models.py:530-544 `mass_str`, given `atomic_weight`, its uncertainty and
`is_radioactive`.  `dec = np.abs(np.floor(np.log10(np.abs(u)))).astype(int)`:
for u = 0 or inf the float is infinite and the cast saturates (observed on this
ARM machine; undefined in C), for nan it gives 0. -/
def massStr (w u : Option Float) (radioactive : Bool) : Except String String :=
  match u with
  | none => if radioactive then (do pure s!"[{← fmtPrec w 0}]") else fmtPrec w 3
  | some u =>
    let l := (Float.abs u).log10
    let dec : Nat :=
      if l.isNaN then 0
      else if l.isInf && l > 0.0 then 5
      else if l.isInf then 5      -- log10 0 = -inf, np.abs -> inf
      else min (floorInt l).natAbs 5
    if radioactive then (do pure s!"[{← fmtPrec w dec}]") else fmtPrec w dec

/-- models.py:907-914 `oxides`, from the element symbol and its oxidation states. -/
def oxides (symbol : String) (oxistates : List Int) : List String :=
  (oxistates.filter (· > 0)).filterMap fun ox =>
    (Utils.coeffs ox).map fun (cme, co) =>
      let f (c : Int) := if c != 1 then toString c else ""
      s!"{symbol}{f cme}O{f co}"

end MendeleevLean.Ion
