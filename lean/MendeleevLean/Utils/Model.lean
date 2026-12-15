import MendeleevLean.Common.Py
/-! Mirror of `mendeleev/utils.py` at b30426e. -/
namespace MendeleevLean.Utils
open MendeleevLean.Py

/-- utils.py:14-23
```
lcm = abs(a * b) // math.gcd(a, b)
return lcm // a, lcm // b
``` -/
def coeffs (a : Int) (b : Int := 2) : Option (Int × Int) := do
  let lcm ← floorDiv (a * b).natAbs (gcd a b)
  let x ← floorDiv lcm a
  let y ← floorDiv lcm b
  return (x, y)

end MendeleevLean.Utils
