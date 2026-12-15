import MendeleevLean.Common.Driver
import MendeleevLean.Utils.Model
open Lean MendeleevLean

def handle (j : Json) : Except String PyRes := do
  match ← getS j "fn" with
  | "coeffs" =>
    match Utils.coeffs (← getI j "a") (← getI j "b") with
    | some (x, y) => return .ok (Json.arr #[x, y])
    | none => return .exc "ZeroDivisionError"
  | f => throw s!"unknown fn {f}"

def main : IO Unit := runDriver handle
