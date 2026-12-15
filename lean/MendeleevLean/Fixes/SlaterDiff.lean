import MendeleevLean.Common.Driver
import MendeleevLean.Fixes.Slater
open Lean MendeleevLean MendeleevLean.Econf MendeleevLean.Econf.Fixes

/-- Race driver for the patched `slater_screening`: request `{conf, n, o, alle}`. -/
def handle (j : Json) : Except String PyRes := do
  let conf ← getS j "conf"
  match parse conf with
  | .error e => return .exc e        -- the constructor raises first
  | .ok c =>
    let n ← getI j "n"
    let o ← getS j "o"
    let alle ← (← j.getObjVal? "alle").getBool?
    match slaterScreeningFixed c n o alle with
    | .ok x => return .ok (fbits x)
    | .error e => return .exc e

def main : IO Unit := runDriver handle
