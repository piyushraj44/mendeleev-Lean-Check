import MendeleevLean.Common.Py
/-! Mirror of `mendeleev/econf.py` at b30426e (class `ElectronicConfiguration`).

A configuration is Python's `OrderedDict[(n, orbital)] -> electrons`, modelled as an
association list that keeps insertion order. Python exceptions are modelled as
`Except String`, where the string is the exception class name (`"IndexError"`, ...). -/
namespace MendeleevLean.Econf

/-- Dictionary key `(n, "s")`. -/
abbrev Key := Nat × String
/-- `OrderedDict` of occupations, in insertion order. -/
abbrev Conf := List (Key × Nat)
/-- Python-style result: `.error cls` is "raises `cls`". -/
abbrev Py := Except String

instance {α} [DecidableEq α] : DecidableEq (Py α) := fun a b =>
  match a, b with
  | .ok x, .ok y => if h : x = y then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .error x, .error y => if h : x = y then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .ok _, .error _ => isFalse (by intro e; cases e)
  | .error _, .ok _ => isFalse (by intro e; cases e)

/-- econf.py:11 `ORBITALS`. -/
def orbitals : List String := ["s", "p", "d", "f", "g", "h", "i", "j", "k"]
/-- econf.py:12 `SHELLS`. -/
def shells : List String := ["K", "L", "M", "N", "O", "P", "Q"]

/-- econf.py:15-26 `get_l`: index in `ORBITALS`, else `ValueError`. -/
def getL (s : String) : Py Nat :=
  match orbitals.findIdx? (· == s.toLower) with
  | some i => .ok i
  | none => .error "ValueError"

/-- econf.py:29-31 `subshell_degeneracy`. -/
def subshellDegeneracy (s : String) : Py Nat := do return 2 * (← getL s) + 1

/-- econf.py:34-38 `subshell_capacity`. -/
def subshellCapacity (s : String) : Py Nat := do return 2 * (← subshellDegeneracy s)

/-! ### Parsing (econf.py:131-161) -/

/-- econf.py:71-80 noble gas cores, in the dict's insertion order. -/
def nobleStrs : List (String × String) :=
  [("He", "1s2"), ("Ne", "1s2 2s2 2p6"), ("Ar", "1s2 2s2 2p6 3s2 3p6"),
   ("Kr", "1s2 2s2 2p6 3s2 3p6 4s2 3d10 4p6"),
   ("Xe", "1s2 2s2 2p6 3s2 3p6 4s2 3d10 4p6 5s2 4d10 5p6"),
   ("Rn", "1s2 2s2 2p6 3s2 3p6 4s2 3d10 4p6 5s2 4d10 5p6 6s2 4f14 5d10 6p6")]

/-- `str.split()`: split a character list on whitespace, dropping empty pieces. -/
def splitWs (cs : List Char) : List (List Char) :=
  let rec go : List Char → List Char → List (List Char) → List (List Char)
    | [], cur, acc => (if cur.isEmpty then acc else cur.reverse :: acc).reverse
    | c :: rest, cur, acc =>
      if c.isWhitespace then go rest [] (if cur.isEmpty then acc else cur.reverse :: acc)
      else go rest (c :: cur) acc
  go cs [] []

/-- Digit characters to a number (`int(...)` of a digit string). -/
def digitsToNat (ds : List Char) : Nat := ds.foldl (fun a c => 10 * a + (c.toNat - 48)) 0

/-- `shellre.match(item).group("n","o","e")` for the default
`(?P<n>\d)(?P<o>[spdfghijk])(?P<e>\d+)?` (econf.py:127). `re.match` anchors only at the start,
so trailing junk is ignored. A missing occupation is `None`, turned into 1 by the callers. -/
def matchShell : List Char → Option (Nat × String × Nat)
  | c0 :: c1 :: rest =>
    if c0.isDigit && "spdfghijk".toList.contains c1 then
      let ds := rest.takeWhile Char.isDigit
      some (c0.toNat - 48, String.singleton c1, if ds.isEmpty then 1 else digitsToNat ds)
    else none
  | _ => none

/-- `atomre.match(item).group(1)` for `\[([A-Z][a-z]*)\]` (econf.py:115). -/
def matchAtom : List Char → Option String
  | '[' :: c :: rest =>
    if 'A' ≤ c && c ≤ 'Z' then
      let lows := rest.takeWhile (fun x => 'a' ≤ x && x ≤ 'z')
      match rest.drop lows.length with
      | ']' :: _ => some (String.ofList (c :: lows))
      | _ => none
    else none
  | _ => none

/-- `OrderedDict` item assignment: an existing key keeps its position, takes the new value. -/
def odSet (c : Conf) (k : Key) (v : Nat) : Conf :=
  if c.any (·.1 == k) then c.map (fun p => if p.1 == k then (k, v) else p) else c ++ [(k, v)]

/-- `OrderedDict(list_of_pairs)`. -/
def odOfList (l : Conf) : Conf := l.foldl (fun c p => odSet c p.1 p.2) []

/-- The shell tokens of a list of items, each `(n, o, e)` becoming `((n, o), e)`
(econf.py:149-159). Items that do not match the regex are skipped. -/
def shellPairs (items : List (List Char)) : Conf :=
  odOfList ((items.filterMap matchShell).map fun (n, o, e) => ((n, o), e))

/-- econf.py:131-161 `parse` (only the default regexes). `IndexError` on an empty string
(`citems[0]`), `KeyError` for an unknown `[Symbol]` core. -/
def parse (s : String) : Py Conf :=
  match splitWs s.toList with
  | [] => .error "IndexError"
  | first :: rest =>
    match matchAtom first with
    | some sym =>
      match nobleStrs.lookup sym with
      | none => .error "KeyError"
      | some ns =>
        let core := shellPairs (splitWs ns.toList)
        .ok (odOfList (core ++ shellPairs rest))
    | none => .ok (shellPairs (first :: rest))

/-- The six noble gas cores as configurations. -/
def nobleConf (sym : String) : Conf :=
  match nobleStrs.lookup sym with
  | some ns => shellPairs (splitWs ns.toList)
  | none => []

/-- Madelung sort key `(n + l, n)` used all over econf.py (e.g. the setter, `sort`, `last_subshell`). -/
def madelung (k : Key) : Nat × Nat := (k.1 + (getL k.2 |>.toOption |>.getD 0), k.1)

/-- `sorted(items, key=lambda x: (x[0][0] + get_l(x[0][1]), x[0][0]))`. Keys are unique and
`(n + l, n)` determines `(n, l)`, so there are no ties and the sort is deterministic. -/
def madelungSort (c : Conf) : Conf :=
  c.mergeSort fun a b =>
    let x := madelung a.1
    let y := madelung b.1
    x.1 < y.1 || (x.1 == y.1 && x.2 ≤ y.2)

/-- econf.py:368-372 `to_str`. -/
def toStr (c : Conf) : String :=
  " ".intercalate (c.map fun (k, v) => s!"{k.1}{k.2}{v}")

/-! ### Core and valence (econf.py:163-184) -/

/-- econf.py:163-175 `get_largest_core`: the largest noble gas whose items all occur in the
configuration, searching Rn, Xe, ..., He. Python falls off the end of the loop and returns
`None` when there is none (e.g. hydrogen). -/
def getLargestCore (c : Conf) : Option (String × Conf) :=
  (nobleStrs.reverse.map (·.1)).findSome? fun s =>
    let nob := nobleConf s
    if nob.all (fun p => c.contains p) then some (s, nob) else none

/-- econf.py:177-184 `get_valence`: `_, core_conf = self.get_largest_core()` unpacks `None`
-> `TypeError` when there is no core. The valence is the set difference, re-sorted by the
`dict` setter. -/
def getValence (c : Conf) : Py Conf :=
  match getLargestCore c with
  | none => .error "TypeError"
  | some (_, core) => .ok (madelungSort (c.filter fun p => !core.contains p))

/-- econf.py:186-199 `sort(inplace=False)`. -/
def sortConf (c : Conf) : Conf := madelungSort c

/-! ### Shell bookkeeping (econf.py:201-264) -/

/-- econf.py:212-214 `max_n`; `max()` of nothing is `ValueError`. -/
def maxN (c : Conf) : Py Nat :=
  match c with
  | [] => .error "ValueError"
  | p :: ps => .ok (ps.foldl (fun m q => max m q.1.1) p.1.1)

/-- econf.py:201-206 `electrons_per_shell`: `zip(range(1, max_n+1), SHELLS)`. -/
def electronsPerShell (c : Conf) : Py (List (String × Nat)) := do
  let m ← maxN c
  let ns := (List.range m).map (· + 1)
  return (ns.zip shells).map fun (n, s) =>
    (s, (c.filter fun p => p.1.1 == n).foldl (fun a p => a + p.2) 0)

/-- econf.py:208-210 `shell2int`: iterates over the *keys* `(n, o)` yet reads `x[2]`,
so it raises `IndexError` on every non-empty configuration. -/
def shell2int (c : Conf) : Py (List (Nat × Nat × Nat)) :=
  c.mapM fun (k, _) => do
    let _ ← getL k.2        -- `get_l(x[1])` is evaluated before `x[2]`
    throw "IndexError"      -- `x[2]` on a 2-tuple

/-- econf.py:216-229 `max_l`: the letter of the largest `l` among subshells of shell `n`. -/
def maxL (c : Conf) (n : Int) : Py String := do
  let ls ← (c.filter fun p => (p.1.1 : Int) == n).mapM fun p => getL p.1.2
  match ls with
  | [] => .error "ValueError"
  | l :: rest => return (orbitals.getD (rest.foldl max l) "")

/-- econf.py:231-240 `last_subshell`. -/
def lastSubshell (c : Conf) (wrt : String := "order") : Py (Key × Nat) :=
  if wrt.toLower == "order" then
    match c.getLast? with
    | some p => .ok p
    | none => .error "IndexError"
  else if wrt.toLower == "aufbau" then
    match (madelungSort c).getLast? with
    | some p => .ok p
    | none => .error "IndexError"
  else .error "ValueError"

/-- econf.py:242-260 `nvalence`. `none` for `method` is Python's `None`. -/
def nvalence (c : Conf) (block : String) (period : Int) (method : Option String := none) :
    Py Nat :=
  let get (n : Int) (o : String) : Nat :=
    match c.find? (fun p => (p.1.1 : Int) == n && p.1.2 == o) with
    | some p => p.2
    | none => 0
  if block == "s" || block == "p" then
    -- the generator calls `self.max_n()` per item, so an empty configuration never raises
    match c with
    | [] => .ok 0
    | _ => do
      let m ← maxN c
      return (c.filter fun p => p.1.1 == m).foldl (fun a p => a + p.2) 0
  else if block == "d" then
    if method == some "simple" then .ok 2 else .ok (get period "s" + get (period - 1) "d")
  else if block == "f" then
    if method == some "simple" then .ok 2
    else .ok (get period "s" + get period "p" + get (period - 1) "d" + get (period - 2) "f")
  else .error "ValueError"

/-- econf.py:262-264 `ne`. -/
def ne (c : Conf) : Nat := c.foldl (fun a p => a + p.2) 0

/-! ### Spin (econf.py:291-316, 266-269, 318-324) -/

/-- Numbers for one subshell: `(pairs, alpha, beta, unpaired)`, econf.py:300-316.
`ssd` is the degeneracy, `nele` the occupation. Integers because over-full subshells can
drive some values negative in Python too. -/
def spinNums (ssd nele : Nat) : Int × Int × Int × Int :=
  if nele == 2 * ssd then (ssd, ssd, ssd, 0)
  else
    let pairs : Int := ((nele % ssd) * (nele / ssd) : Nat)
    let alpha : Int := nele - pairs
    let beta : Int := nele - alpha
    (pairs, alpha, beta, nele - pairs * 2)

/-- econf.py:291-316 `spin_occupations`. -/
def spinOccupations (c : Conf) : Py (List (Key × (Int × Int × Int × Int))) :=
  c.mapM fun (k, nele) => do
    let _ ← subshellCapacity k.2
    let ssd ← subshellDegeneracy k.2
    return (k, spinNums ssd nele)

/-- econf.py:266-269 `unpaired_electrons`. -/
def unpairedElectrons (c : Conf) : Py Int := do
  let so ← spinOccupations c
  return so.foldl (fun a p => a + p.2.2.2.2) 0

/-- econf.py:318-324 `spin_only_magnetic_moment`: `math.sqrt(ue * (ue + 2))`; a negative
argument is a `ValueError` (math domain error). -/
def magneticMoment (c : Conf) : Py Float := do
  let ue ← unpairedElectrons c
  if ue * (ue + 2) < 0 then throw "ValueError"
  return Float.sqrt (Float.ofInt (ue * (ue + 2)))

/-! ### Ionization (econf.py:271-289) -/

/-- econf.py:271-289 `ionize`: re-parse `str(self)` (so an empty configuration raises
`IndexError`), then `n` times drop one electron from the last subshell in insertion order. -/
def ionize (c : Conf) (n : Int) : Py Conf := do
  let start ← parse (toStr c)
  let rec go : Nat → Conf → Py Conf
    | 0, cur => .ok cur
    | k + 1, cur =>
      match cur.getLast? with
      | none => .error "ValueError"
      | some (key, e) =>
        if e > 1 then go k (odSet cur key (e - 1))
        else if e == 1 then go k cur.dropLast
        else go k cur
  go n.toNat start

/-! ### Slater screening (econf.py:326-366) -/

/-- CPython (3.12+) `sum()` of a list of floats: the first item is `0 + x = x`, the rest use
Neumaier compensated summation, and the compensation is added at the end (bltinmodule.c,
`builtin_sum_impl`). A plain left fold differs from it in the last bit. -/
def pySumF : List Float → Float
  | [] => 0.0
  | x0 :: rest =>
    let (f, c) := rest.foldl (fun (f, c) x =>
      let t := f + x
      let c := if Float.abs f ≥ Float.abs x then c + ((f - t) + x) else c + ((x - t) + f)
      (t, c)) (x0, 0.0)
    if c != 0.0 && c.isFinite then f + c else f

/-- econf.py:326-366 `slater_screening`, with the same operations in the same order:
integer sums are exact, `sum(v * 0.85)` and `sum(float(v))` use `pySumF`, and
the result is `(n1 + n2) + vale * coeff`. -/
def slaterScreening (c : Conf) (n : Int) (o : String) (alle : Bool := false) : Py Float :=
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
    let n1 := fsum (fun p => n0 p == n && p.1.2 != o) Float.ofNat
    let n2 := fsum (fun p => 1 ≤ n0 p && n0 p < n) Float.ofNat
    .ok (n1 + n2 + vale * coeff)
  else .error "ValueError"

end MendeleevLean.Econf
