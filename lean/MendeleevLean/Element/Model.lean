/-! Mirror of the Element / Isotope logic in `mendeleev/models.py` at b30426e.

The Python classes read their data from a database.  The model is pure: the data
the code looks at (attribute values, isotope lists, phase transitions) is passed in
as plain arguments, and the model computes what the Python method computes.
Python exceptions are modelled as `Except String _` where the string is the class name. -/
namespace MendeleevLean.Element

/-! ## Float helpers -/

/-- Python `int(x)` for a float (truncation toward zero), exact for any finite size.
`int(nan)` is `ValueError`, `int(inf)` is `OverflowError`. -/
def floatToInt (x : Float) : Except String Int :=
  if x.isNaN then .error "ValueError"
  else if x.isInf then .error "OverflowError"
  else if x == 0 then .ok 0
  else
    -- x = m * 2^e with 0.5 <= |m| < 1, so |x| = (|m| * 2^53) * 2^(e-53) with an integer mantissa
    let (m, e) := (x.abs).frExp
    let mant : Int := (m * 9007199254740992.0).toUInt64.toNat
    let sh : Int := e - 53
    let mag : Int := if sh ≥ 0 then mant * (2 ^ sh.toNat : Nat) else mant / (2 ^ (-sh).toNat : Nat)
    .ok (if x < 0 then -mag else mag)

/-- CPython `math.isclose(a, b, rel_tol=rel, abs_tol=0.0)` (mathmodule.c). -/
def isClose (a b : Float) (rel : Float) : Bool :=
  if a == b then true
  else if a.isInf || b.isInf then false
  else
    let diff := (b - a).abs
    diff ≤ (rel * b).abs || diff ≤ (rel * a).abs

/-! ## Electronegativity dispatch (models.py:705-746) -/

/-- What a Python method returned, as far as the checks care: a number, `None`,
or something else (named by its Python type, e.g. `dict`). -/
inductive Val where
  | num (x : Float)
  | none
  | other (ty : String)

/-- One value of the `scales` dict (models.py:708-724): either a bound method
(calling it yields `r`, a value or an exception name) or a stored attribute such as
`self.en_miedema` (a float or `None`, which is not callable). -/
inductive Entry where
  | method (r : Except String Val)
  | stored (v : Option Float)

/-- The keys of the `scales` dict, in the order of models.py:708-724. -/
def scaleNames : List String :=
  ["allen", "allred-rochow", "cottrell-sutton", "ghosh", "gordy", "gunnarsson-lundqvist",
   "li-xue", "martynov-batsanov", "miedema", "mullay", "mulliken", "nagle", "pauling",
   "robles-bartolotti", "sanderson"]

/-- Result of `electronegativity_scales(name)`. -/
inductive ScalesRes where
  | entry (e : Entry)
  | names (l : List String)

/-- `sorted(list_of_str)` -/
def sortStrings (l : List String) : List String :=
  l.mergeSort (fun a b => a < b || a == b)

/-- models.py:705-735. `table` gives the dict value for each name; `name` is the argument
(`None` and `""` are falsy and return the list of names). -/
def scales (table : String → Entry) (name : Option String) : Except String ScalesRes :=
  match name with
  | some n =>
    if n.isEmpty then .ok (.names (sortStrings scaleNames))
    else if scaleNames.contains n then .ok (.entry (table n))
    else .error "ValueError"
  | none => .ok (.names (sortStrings scaleNames))

/-- models.py:737-746: `self.electronegativity_scales(name=scale)(**kwargs)`.
Calling a stored float/`None`, or the list of names, is a `TypeError`. -/
def electronegativity (table : String → Entry) (scale : Option String) : Except String Val :=
  match scales table scale with
  | .error c => .error c
  | .ok (.names _) => .error "TypeError"
  | .ok (.entry (.stored _)) => .error "TypeError"
  | .ok (.entry (.method r)) => r

/-! ## Isotopes -/

/-- The two fields of an isotope that `mass_number` reads. -/
structure Iso where
  massNumber : Int
  abundance : Option Float

/-- models.py:1196: `return not self.is_radioactive` -/
def isStable (isRadioactive : Bool) : Bool := !isRadioactive

/-- models.py:517-531 (`max(..., key=abundance)` returns the first maximal item). -/
def massNumber (atomicWeight : Option Float) (isotopes : List Iso) : Except String Int :=
  match isotopes with
  | [] =>
    match atomicWeight with
    | none => .error "TypeError"       -- int(None)
    | some w => floatToInt w
  | first :: _ =>
    let withAbu := isotopes.filterMap fun i => i.abundance.map fun a => (i.massNumber, a)
    match withAbu with
    | [] => .ok first.massNumber
    | h :: t =>
      .ok (t.foldl (fun best x => if x.2 > best.2 then x else best) h).1

/-- models.py:497-502: `self.mass_number - self.protons`. -/
def neutrons (atomicWeight : Option Float) (isotopes : List Iso) (z : Int) : Except String Int :=
  match massNumber atomicWeight isotopes with
  | .ok a => .ok (a - z)
  | .error c => .error c

/-! ## Boiling / melting point (models.py:440-484) -/

/-- Result of the property: the value and whether a `UserWarning` was issued.
`pts` is the list `[pt.boiling_point for pt in self.phase_transitions]`
(the same code, with `melting_point`, is models.py:463-484). -/
def transitionPoint (pts : List (Option Float)) : Except String (Option Float × Bool) :=
  match pts with
  | [p] => .ok (p, false)
  | [p, q] =>
    match p, q with
    | some a, some b =>
      if isClose a b 0.01 then .ok (p, false) else .ok (none, true)
    | _, _ => .error "TypeError"      -- math.isclose(None, ...)
  | _ => .ok (none, false)

/-! ## InChI and NIST URL (models.py:405-410, 486-490) -/

/-- models.py:410: `f"InchI=1S/{self.symbol}"` -/
def inchi (symbol : String) : String := "InchI=1S/" ++ symbol

def hexDigit (n : Nat) : Char := "0123456789ABCDEF".toList.getD n '0'

/-- `urllib.parse.quote(s)` with the default `safe='/'`: unreserved ASCII
(letters, digits, `_.-~`) and `/` stay, every other UTF-8 byte becomes `%XX`. -/
def quote (s : String) : String :=
  s.toUTF8.data.foldl (init := "") fun acc b =>
    let n := b.toNat
    let c := Char.ofNat n
    if (n < 128) && (c.isAlphanum || c == '_' || c == '.' || c == '-' || c == '~' || c == '/') then
      acc.push c
    else
      (acc.push '%').push (hexDigit (n / 16)) |>.push (hexDigit (n % 16))

/-- models.py:486-490 -/
def nistUrl (symbol : String) : String :=
  "https://webbook.nist.gov/cgi/inchi/" ++ quote (inchi symbol)

/-! ## Oxidation states (models.py:611-636) -/

structure Ox where
  state : Int
  category : Option String

/-- `sorted(list_of_int)` -/
def sortInts (l : List Int) : List Int := l.mergeSort (fun a b => a ≤ b)

def oxidationStates (category : Option String) (all : List Ox) : Except String (List Int) :=
  match category with
  | some "all" => .ok (sortInts (all.map (·.state)))
  | some "main" => .ok (sortInts ((all.filter (·.category == some "main")).map (·.state)))
  | some "extended" => .ok (sortInts ((all.filter (·.category == some "extended")).map (·.state)))
  | _ => .error "ValueError"

/-! ## Unit accessor `UnitMixin.__getattr__` (models.py:144-163) -/

/-- What `getattr(self, attr_name)` does for the attribute behind `name_u`. -/
inductive AttrKind where
  | missing                  -- no such attribute (AttributeError)
  | raises (cls : String)    -- a property that raises this exception
  | none                     -- the value is `None`
  | num (x : Float)          -- a number
  | method                   -- a bound method (`value * ureg(unit)` fails)
  | str (s : String)         -- a string value: pint wraps it, `"abc" * Quantity(n, u)` repeats it n times

/-- The result of `obj.<name>`. -/
inductive UnitRes where
  | err (cls : String)
  | none
  | quantity (x : Float) (unit : String)
  | quantityStr (s : String) (unit : String)   -- a "quantity" whose magnitude is a string

/-- `ureg("100 fm^2")` is a quantity with magnitude 100, not just a unit: a unit string
that starts with an integer carries it as a factor (`1` otherwise).  Only integer
prefixes occur in the database. -/
def unitFactor (u : String) : Nat :=
  let digits := u.toList.takeWhile Char.isDigit
  if digits.isEmpty then 1
  else digits.foldl (fun n c => n * 10 + (c.toNat - '0'.toNat)) 0

/-- pint parses a unit string as an arithmetic expression: a `/` (true division) or a
fractional exponent makes the numeric prefactor a float (`ureg("1/pm")` has magnitude
`1.0`), otherwise it stays an int.  Only matters for string values, because
`"abc" * 1.0` is a `TypeError` but `"abc" * 1` is not. -/
def unitFactorIsInt (u : String) : Bool := !(u.contains '/' || u.contains '.')

/-- `unit` is `UNIT_CACHE.get((class_name, attr_name))`. -/
def unitAccess (name : String) (kind : AttrKind) (unit : Option String) : UnitRes :=
  if name.endsWith "_u" then
    match kind with
    | .missing => .err "AttributeError"                       -- hasattr is False
    | .raises c => .err c                                     -- hasattr only swallows AttributeError
    | _ =>
      match unit with
      | none => .err "AttributeError"
      | some u =>
        match kind with
        | .none => .none
        | .method => .err "TypeError"
        | .num x => .quantity (x * Float.ofNat (unitFactor u)) u
        | .str s =>
          if unitFactorIsInt u then .quantityStr (String.join (List.replicate (unitFactor u) s)) u
          else .err "TypeError"
        | _ => .err "AttributeError"
  else .err "AttributeError"

end MendeleevLean.Element
