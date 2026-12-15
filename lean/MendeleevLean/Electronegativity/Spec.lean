import MendeleevLean.Electronegativity.Model
/-! What the electronegativity and reactivity code SHOULD compute: the textbook
definitions, written the obvious way on `Float`.  `Props.lean` compares the model of
the library against these. -/
namespace MendeleevLean.Electronegativity.Spec

/-- Mulliken: `χ = (I + A) / 2`. -/
def mulliken (i a : Float) : Float := (i + a) / 2.0

/-- Absolute hardness as the docstring and `Element.hardness` define it:
`η = (I − A) / 2`. -/
def hardness (i a : Float) : Float := (i - a) / 2.0

/-- Parr and Pearson's other convention, `η = I − A` (twice the value above). -/
def hardnessParr (i a : Float) : Float := i - a

/-- Softness `S = 1 / (2η)`. -/
def softness (eta : Float) : Float := 1.0 / (2.0 * eta)

/-- Chemical potential `μ = −χ`. -/
def chemicalPotential (i a : Float) : Float := - mulliken i a

/-- Electrophilicity `ω = μ² / (2η)`. -/
def electrophilicity (mu eta : Float) : Float := mu * mu / (2.0 * eta)

/-- What the docstring writes: `ω = μ / (2η)` (no square). -/
def electrophilicityDocstring (mu eta : Float) : Float := mu / (2.0 * eta)

/-- Allred–Rochow: `χ ∝ Z_eff / r²` (proportionality constant 1). -/
def allredRochow (zeff r : Float) : Float := zeff / (r * r)

/-- Gordy: `χ ∝ Z_eff / r`. -/
def gordy (zeff r : Float) : Float := zeff / r

/-- Cottrell–Sutton: `χ ∝ √(Z_eff / r)`. -/
def cottrellSutton (zeff r : Float) : Float := Float.sqrt (zeff / r)

/-- Nagle: `χ = ∛(n / α)`. -/
def nagle (n alpha : Float) : Float := Float.cbrt (n / alpha)

/-- Sanderson: `χ = (r_ng / r)³`, a number. -/
def sanderson (rNg r : Float) : Float := let q := rNg / r; q * q * q

/-- Li–Xue: `n* · √(I / Ry) · 100 / r`. -/
def liXue (nStar i r : Float) : Float := nStar * Float.sqrt (i / RY) * 100.0 / r

/-- Martynov–Batsanov: `χ = √((1/n) Σ I_k)`, summed left to right. -/
def martynovBatsanov (is : List Float) : Float :=
  Float.sqrt ((is.foldl (· + ·) 0.0) / Float.ofNat is.length)

/-- Parr–Pearson charge transfer: `ΔN = (χ_A − χ_B) / (2 (η_A + η_B))`. -/
def deltaN (chiA chiB etaA etaB : Float) : Float := (chiA - chiB) / (2.0 * (etaA + etaB))

end MendeleevLean.Electronegativity.Spec
