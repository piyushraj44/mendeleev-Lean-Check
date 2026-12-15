/-! Mirror of `mendeleev/electronegativity.py` and of the electronegativity and
reactivity methods in `models.py` / `mendeleev.py` (deltaN), pinned at b30426e.

Every function follows the Python line by line, with the same floating-point
operation order, so results agree bit for bit.  Python's `None` is `Option`, and
Python exceptions are `PyExc`.  The Element-level wrappers take the data that the
Python methods read from `self` (ionization energies, electron affinity, ...) as
plain arguments.

Float conventions used below:
* Plain Python floats: `/` raises `ZeroDivisionError` on a zero divisor, and `**`
  raises `OverflowError` when a finite base overflows.
* NumPy scalars/arrays (`np.power`, `np.sqrt`, `np.float64 / x`): IEEE, never raise. -/
namespace MendeleevLean.Electronegativity

/-- The Python exception classes these functions can raise. -/
inductive PyExc where
  | typeError | valueError | zeroDivision | overflow | unboundLocal
  /-- `numpy._core._exceptions._UFuncNoLoopError`'s relative `UFuncTypeError`, a `TypeError`
  subclass raised when `lstsq` receives an object-dtype array. -/
  | ufuncTypeError
  deriving DecidableEq, Repr

def PyExc.name : PyExc → String
  | .typeError => "TypeError"
  | .valueError => "ValueError"
  | .zeroDivision => "ZeroDivisionError"
  | .overflow => "OverflowError"
  | .unboundLocal => "UnboundLocalError"
  | .ufuncTypeError => "UFuncTypeError"

abbrev PyM := Except PyExc

/-- Python `a / b` on two Python floats: a zero divisor raises. -/
def pyDiv (a b : Float) : PyM Float :=
  if b == 0.0 then .error .zeroDivision else .ok (a / b)

/-- Python `x ** y` on Python floats (finite base): overflow raises `OverflowError`. -/
def pyPow (x y : Float) : PyM Float :=
  let r := Float.pow x y
  if r.isInf && !x.isInf then .error .overflow else .ok r

/-- electronegativity.py:11 -/
def RY : Float := 13.605693009

/-- electronegativity.py:15-42.  The tables hold the two `source`s; a missing `n`
gives `None` (so the caller later fails with `TypeError`); an unknown source raises
`ValueError`. -/
def nEffective (n : Int) (source : String := "slater") : PyM (Option Float) :=
  let slater : List (Int × Float) := [(1, 1.0), (2, 2.0), (3, 3.0), (4, 3.7), (5, 4.0), (6, 4.2)]
  let zhang : List (Int × Float) :=
    [(1, 0.85), (2, 1.99), (3, 2.89), (4, 3.45), (5, 3.85), (6, 4.36), (7, 4.99)]
  let look (t : List (Int × Float)) : Option Float := (t.find? (·.1 == n)).map (·.2)
  if source == "slater" then .ok (look slater)
  else if source == "zhang" then .ok (look zhang)
  else .error .valueError

/-! ### NumPy pairwise summation (`np.array(x).mean()`) -/

/-- NumPy `pairwise_sum` for doubles (loops.c.src): plain loop below 8 elements,
8 interleaved accumulators up to 128, recursive halving (multiple of 8) above. -/
partial def pairwiseSum (a : Array Float) (off n : Nat) : Float :=
  if n < 8 then Id.run do
    let mut res : Float := 0.0
    for i in [0:n] do res := res + a[off + i]!
    return res
  else if n ≤ 128 then Id.run do
    let mut r : Array Float := (Array.range 8).map fun j => a[off + j]!
    let lim := n - n % 8
    let mut i := 8
    while i < lim do
      for j in [0:8] do r := r.set! j (r[j]! + a[off + i + j]!)
      i := i + 8
    let mut res := ((r[0]! + r[1]!) + (r[2]! + r[3]!)) + ((r[4]! + r[5]!) + (r[6]! + r[7]!))
    while i < n do
      res := res + a[off + i]!
      i := i + 1
    return res
  else
    let n2 := n / 2 - (n / 2) % 8
    pairwiseSum a off n2 + pairwiseSum a (off + n2) (n - n2)

/-- `np.array(xs).mean()`: `np.add.reduce` over a float array, divided by the count. -/
def npMean (xs : List Float) : Float :=
  let a := xs.toArray
  let s := pairwiseSum a 0 a.size
  s / Float.ofNat a.size

/-! ### interpolate_property (electronegativity.py:46-77) -/

/-- Shape of the value that `interpolate_property` returns. -/
inductive NumKind where
  | array1   -- a 1-element `ndarray` (inside the data range, from `np.interp([x], ..)`)
  | scalar   -- a NumPy scalar (outside the range, from `np.poly1d(fit)(x)`)
  deriving DecidableEq, Repr

structure NumRes where
  kind : NumKind
  v : Float
  /-- True when the value comes from the `np.polyfit` branch.  `polyfit` runs LAPACK
  `gelsd`, which cannot be reproduced bit for bit here, so Lean uses an exact
  least-squares formula and agrees only to rounding error (~1e-15 relative). -/
  extrapolated : Bool

/-- Index of the last element `≤ x` (`xs` sorted, `x ≥ xs[0]`); the C code finds it
by guided binary search, which for sorted data gives the same index. -/
def lastLE (xs : Array Float) (x : Float) : Nat := Id.run do
  let mut j := 0
  for i in [0:xs.size] do
    if xs[i]! ≤ x then j := i
  return j

/-- C body of `np.interp` for one in-range point (compiled_base.c `arr_interp`). -/
def npInterp1 (x : Float) (xp fp : Array Float) : Float :=
  let n := xp.size
  let j := lastLE xp x
  if j + 1 == n then fp[j]!
  else if xp[j]! == x then fp[j]!
  else
    let slope := (fp[j+1]! - fp[j]!) / (xp[j+1]! - xp[j]!)
    -- NumPy's build contracts `slope * (x - xp[j]) + fp[j]` into one fused multiply-add
    let d := Float.fma slope (x - xp[j]!) fp[j]!
    if d.isNaN then
      let d2 := Float.fma slope (x - xp[j+1]!) fp[j+1]!
      if d2.isNaN && fp[j]! == fp[j+1]! then fp[j]! else d2
    else d

/-- Degree-1 least-squares line through the points, as `(slope, intercept)`; stands
for `np.polyfit(x, y, 1)` (see `NumRes.extrapolated`). -/
def lsqLine (xs ys : List Float) : Float × Float :=
  let n := Float.ofNat xs.length
  let xm := (xs.foldl (· + ·) 0.0) / n
  let ym := (ys.foldl (· + ·) 0.0) / n
  let sxx := (xs.map fun x => (x - xm) * (x - xm)).foldl (· + ·) 0.0
  let sxy := ((xs.zip ys).map fun p => (p.1 - xm) * (p.2 - ym)).foldl (· + ·) 0.0
  let slope := sxy / sxx
  (slope, ym - slope * xm)

/-- electronegativity.py:46-77, for `poly_deg = 1` (the only value the library uses).
`ys` may hold `None` (a missing property), which NumPy cannot convert (`TypeError`).
Inputs are assumed sorted and strictly increasing, as in the library's data. -/
def interpolate (x : Float) (xs : List Float) (ys : List (Option Float)) : PyM NumRes := do
  -- x_ref.min() / x_ref.max() raise ValueError on an empty array
  if xs.isEmpty then throw .valueError
  let lo := xs.foldl (fun a b => if b < a then b else a) xs.head!
  let hi := xs.foldl (fun a b => if b > a then b else a) xs.head!
  if lo ≤ x && x ≤ hi then
    -- np.interp([x], x_ref, y_ref): whole y array is converted to float
    if ys.any Option.isNone then throw .typeError
    let fp := (ys.map fun y => y.getD 0.0).toArray
    return { kind := .array1, v := npInterp1 x xs.toArray fp, extrapolated := false }
  -- extrapolation
  let (xsl, ysl) ←
    if x < lo then pure (xs.take 3, ys.take 3)
    else if x > hi then pure (xs.drop (xs.length - 3), ys.drop (ys.length - 3))
    else throw .unboundLocal   -- x is NaN: neither branch assigns x_slice
  if ysl.any Option.isNone then throw .typeError
  -- a `None` anywhere makes `np.array(y_ref)` an object array, which `lstsq` rejects
  if ys.any Option.isNone then throw .ufuncTypeError
  let yv := ysl.map fun y => y.getD 0.0
  let (m, c) := lsqLine xsl yv
  -- np.poly1d(fit)(x): Horner, y = y * x + p for each coefficient
  let y0 := 0.0 * x + m
  return { kind := .scalar, v := y0 * x + c, extrapolated := true }

/-! ### Scale formulas (electronegativity.py:80-215) -/

/-- `np.power(x, y)` on float64.  NumPy's power loop special-cases the exponents
`2` (`x * x`), `0.5` (`sqrt x`), `1` (`x`) and `-1` (`1 / x`); C `pow` can differ from
these in the last bit (`2`, on this libm) or on signed zeros (`0.5`). -/
def npPow (x y : Float) : Float :=
  if y == 2.0 then x * x
  else if y == 0.5 then Float.sqrt x
  else if y == 1.0 then x
  else if y == -1.0 then 1.0 / x
  else Float.pow x y

/-- :80-89  `zeff / np.power(radius, 2)`; NumPy division never raises. -/
def allredRochow (zeff radius : Option Float) : PyM Float :=
  match zeff, radius with
  | some z, some r => .ok (z / npPow r 2.0)
  | _, _ => .error .typeError

/-- :92-101  `np.sqrt(zeff / radius)`; plain-float division raises on `radius == 0`. -/
def cottrellSutton (zeff radius : Option Float) : PyM Float :=
  match zeff, radius with
  | some z, some r => do return Float.sqrt (← pyDiv z r)
  | _, _ => .error .typeError

/-- :104-113  `zeff / radius` on plain floats. -/
def gordy (zeff radius : Option Float) : PyM Float :=
  match zeff, radius with
  | some z, some r => pyDiv z r
  | _, _ => .error .typeError

/-- :116-133  `n_effective(n, "zhang") * math.sqrt(I / RY) * 100.0 / radius`.
Evaluation order as in Python: `n_effective`, then `sqrt(I / RY)` (`TypeError` for
`None`, `ValueError` for a negative argument), then the multiplication (`TypeError`
if `n_effective` gave `None`), then the division (`TypeError` / `ZeroDivisionError`). -/
def liXue (ionizationEnergy radius : Option Float) (valencePqn : Int) : PyM Float := do
  let n ← nEffective valencePqn "zhang"
  let ie ← match ionizationEnergy with | some v => pure v | none => throw .typeError
  let q := ie / RY
  if q < 0.0 then throw .valueError
  let s := Float.sqrt q
  let n ← match n with | some v => pure v | none => throw .typeError
  let r ← match radius with | some v => pure v | none => throw .typeError
  pyDiv (n * s * 100.0) r

/-- :136-154  `np.sqrt(np.array(ionization_energies).mean())`. -/
def martynovBatsanov (ionizationEnergies : List Float) : Float :=
  Float.sqrt (npMean ionizationEnergies)

/-- :157-190  Mulliken electronegativity from `I` and `A`. -/
def mulliken (ionizationEnergy electronAffinity : Option Float)
    (missingIsZero : Bool := false) : Option Float :=
  if missingIsZero then
    let i := ionizationEnergy.getD 0.0
    let a := electronAffinity.getD 0.0
    some ((i + a) * 0.5)
  else match ionizationEnergy, electronAffinity with
    | none, _ => none
    | some i, none => some (i * 0.5)
    | some i, some a => some ((i + a) * 0.5)

/-- :193-203  `np.power(nvalence / polarizability, 1.0 / 3.0)`; the division is
`int / float`, so a zero polarizability raises `ZeroDivisionError`. -/
def nagle (nvalence : Int) (polarizability : Float) : PyM Float := do
  let q ← pyDiv (Float.ofInt nvalence) polarizability
  return Float.pow q (1.0 / 3.0)

/-- Operand of `sanderson`'s division: what `noble_gas_radius` is in Python. -/
inductive Operand where
  | pyFloat            -- a plain Python float (the type hint's reading)
  | npScalar           -- `np.float64` (what the extrapolation branch returns)
  | array1             -- a 1-element `ndarray` (what the in-range branch returns)
  deriving DecidableEq, Repr

/-- :206-220  `(noble_gas_radius / radius) ** 3`.  The result keeps the operand's
shape: a plain float stays a float (and raises on zero / overflow), a NumPy scalar
stays a scalar, an array stays a 1-element array. -/
def sanderson (radius : Option Float) (ng : Float) (kind : Operand) : PyM (Option NumKind × Float) :=
  match radius with
  | none => .error .typeError
  | some r => match kind with
    | .pyFloat => do
      let q ← pyDiv ng r
      return (none, ← pyPow q 3.0)
    | .npScalar => .ok (some .scalar, Float.pow (ng / r) 3.0)
    | .array1 => .ok (some .array1, Float.pow (ng / r) 3.0)

/-- :223-243  `np.power(zeff / np.power(radius, rpow), apow)` (floats only). -/
def generic (zeff radius : Option Float) (rpow apow : Float := 1.0) : PyM Float :=
  match zeff, radius with
  | some z, some r => .ok (npPow (z / npPow r rpow) apow)
  | _, _ => .error .typeError

/-! ### Element methods (models.py), with `self`'s data as arguments -/

/-- `self.ionenergies`: ionization degree ↦ energy (a `None` value behaves like a
missing key under `.get(k, None) is not None`). -/
abbrev IonEnergies := List (Int × Option Float)

/-- `self.ionenergies.get(k, None)` -/
def ieGet (ie : IonEnergies) (k : Int) : Option Float :=
  match ie.find? (·.1 == k) with
  | some (_, v) => v
  | none => none

/-- models.py:554-590  `hardness(charge)`: `(IE_{q+1} - IE_q) * 0.5`, or
`(IE_1 - EA) * 0.5` for a neutral atom. -/
def hardness (ie : IonEnergies) (ea : Option Float) (charge : Int) : PyM (Option Float) :=
  if charge == 0 then
    match ieGet ie 1, ea with
    | some i, some a => .ok (some ((i - a) * 0.5))
    | _, _ => .ok none
  else if charge > 0 then
    match ieGet ie (charge + 1), ieGet ie charge with
    | some hi, some lo => .ok (some ((hi - lo) * 0.5))
    | _, _ => .ok none
  else .error .valueError

/-- models.py:592-603  `softness`: `1.0 / (2.0 * eta)` on plain floats. -/
def softness (ie : IonEnergies) (ea : Option Float) (charge : Int) : PyM (Option Float) := do
  match ← hardness ie ea charge with
  | none => return none
  | some eta => return some (← pyDiv 1.0 (2.0 * eta))

/-- models.py:689-703  `(ip + ea) ** 2 / (8.0 * (ip - ea))` on plain floats. -/
def electrophilicity (ie : IonEnergies) (ea : Option Float) : PyM (Option Float) :=
  match ieGet ie 1, ea with
  | some ip, some a => do
    let num ← pyPow (ip + a) 2.0
    return some (← pyDiv num (8.0 * (ip - a)))
  | _, _ => .ok none

/-- models.py:836-869  `electronegativity_mulliken(charge, missing_is_zero)`. -/
def enMulliken (ie : IonEnergies) (ea : Option Float) (charge : Int)
    (missingIsZero : Bool) : PyM (Option Float) :=
  if charge == 0 then .ok (mulliken (ieGet ie 1) ea missingIsZero)
  else if charge > 0 then .ok (mulliken (ieGet ie (charge + 1)) (ieGet ie charge) missingIsZero)
  else .error .valueError

/-- models.py:871-874  `electronegativity_nagle`; `None` when no polarizability. -/
def enNagle (nvalence : Int) (pol : Option Float) : PyM (Option Float) :=
  match pol with
  | none => .ok none
  | some p => do return some (← nagle nvalence p)

/-- models.py:808-834  `electronegativity_martynov_batsanov`: collects
`I_1 .. I_nv`, and returns `None` unless `all(...)` is truthy, i.e. when any is
missing or equal to zero (a zero energy is falsy). -/
def enMartynovBatsanov (ie : IonEnergies) (nvalence : Int) : Option Float :=
  let ks := (List.range (if nvalence < 1 then 0 else nvalence.toNat)).map fun i => (Int.ofNat i + 1)
  let vals := ks.map (ieGet ie)
  if vals.all (fun v => match v with | some x => x != 0.0 | none => false) then
    some (martynovBatsanov (vals.map fun v => v.getD 0.0))
  else none

/-- One row of `self.ionic_radii`. -/
structure IonicRadius where
  charge : Int
  coordination : String
  spin : Option String
  ionic : Option Float
  crystal : Option Float

/-- models.py:770-806  `electronegativity_li_xue`: the result is a dict keyed by
`(coordination, spin)`; a repeated key keeps its first position and takes the last
value.  `charge` is `none` when the caller passed a non-int. -/
def enLiXue (ie : IonEnergies) (radii : List IonicRadius) (maxN : Int)
    (charge : Option Int) (radius : String) : PyM (List ((String × Option String) × Float)) := do
  let c ← match charge with
    | some c => if c == 0 then throw .valueError else pure c
    | none => throw .valueError
  if radius != "ionic_radius" && radius != "crystal_radius" then throw .valueError
  let ionE := ieGet ie c
  let rows := radii.filter (·.charge == c)
  let mut out : List ((String × Option String) × Float) := []
  for ir in rows do
    let r := if radius == "ionic_radius" then ir.ionic else ir.crystal
    let v ← liXue ionE r maxN
    let key := (ir.coordination, ir.spin)
    if out.any (·.1 == key) then
      out := out.map fun p => if p.1 == key then (key, v) else p
    else out := out ++ [(key, v)]
  return out

/-- models.py:884-899  `electronegativity_sanderson`: `rows` is
`fetch_by_group(["atomic_number", radius], 18)`. -/
def enSanderson (atomicNumber : Int) (radius : Option Float)
    (rows : List (Int × Option Float)) : PyM (Option NumKind × Float) := do
  -- `atomic_numbers, radii = zip(*results)` fails on an empty result
  if rows.isEmpty then throw .valueError
  let r ← interpolate (Float.ofInt atomicNumber) (rows.map (Float.ofInt ·.1)) (rows.map (·.2))
  sanderson radius r.v (match r.kind with | .array1 => .array1 | .scalar => .npScalar)

/-- mendeleev.py:159-208  `deltaN(...)`: data of the two elements are given as
`(ionenergies, electron affinity)`. -/
def deltaN (e1 e2 : IonEnergies × Option Float) (c1 c2 : Int)
    (missingIsZero : Bool) : PyM (Option Float) := do
  let x1 ← enMulliken e1.1 e1.2 c1 missingIsZero
  let x2 ← enMulliken e2.1 e2.2 c2 missingIsZero
  let h1 ← hardness e1.1 e1.2 c1
  let h2 ← hardness e2.1 e2.2 c2
  match x1, x2, h1, h2 with
  | some a, some b, some p, some q => return some (← pyDiv (a - b) (2.0 * (p + q)))
  | _, _, _, _ => return none

end MendeleevLean.Electronegativity
