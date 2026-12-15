import MendeleevLean.Utils.Model
/-! Claims about `coeffs`, checked by Lean. -/
namespace MendeleevLean.Utils

/-- For every positive oxidation state up to 8, the oxide formula from `coeffs` is
charge-balanced against O²⁻ and in lowest terms. -/
def oxideOk (a : Int) : Bool :=
  match coeffs a with
  | some (x, y) => x * a == y * 2 && Int.gcd x y == 1
  | none => false

theorem coeffs_oxide_balanced : (List.range' 1 8).all (fun a => oxideOk a) = true := by
  decide

/-- `coeffs 0` raises `ZeroDivisionError` in Python. -/
theorem coeffs_zero : coeffs 0 = none := by decide

end MendeleevLean.Utils
