/-! Python integer semantics used by the models. -/
namespace MendeleevLean.Py

/-- Python `a // b` (floor division). `none` means `ZeroDivisionError`. -/
def floorDiv (a b : Int) : Option Int :=
  if b = 0 then none else some (Int.fdiv a b)

/-- Python `math.gcd`, always non-negative. -/
def gcd (a b : Int) : Int := Int.ofNat (Nat.gcd a.natAbs b.natAbs)

end MendeleevLean.Py
