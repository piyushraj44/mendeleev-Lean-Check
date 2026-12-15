import Lean.Data.Json
open Lean

/-! Line-based JSON driver shared by every `*_diff` executable.
Each stdin line is one JSON request, each stdout line is one JSON answer. -/

namespace MendeleevLean

/-- Floats travel as their IEEE-754 bit pattern so both sides compare bit for bit. -/
def fbits (x : Float) : Json := Json.num (x.toBits.toNat : Int)

def ofBits (j : Json) : Except String Float := do
  let n ← j.getNat?
  return Float.ofBits n.toUInt64

def getF (j : Json) (k : String) : Except String Float := do ofBits (← j.getObjVal? k)
def getI (j : Json) (k : String) : Except String Int := do (← j.getObjVal? k).getInt?
def getN (j : Json) (k : String) : Except String Nat := do (← j.getObjVal? k).getNat?
def getS (j : Json) (k : String) : Except String String := do (← j.getObjVal? k).getStr?

/-- Model of a Python result: a value, or an exception class name. -/
inductive PyRes where
  | ok (v : Json)
  | exc (cls : String)

def PyRes.toJson : PyRes → Json
  | .ok v => Json.mkObj [("ok", v)]
  | .exc c => Json.mkObj [("exc", Json.str c)]

partial def runDriver (handle : Json → Except String PyRes) : IO Unit := do
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  let rec loop : IO Unit := do
    let line ← stdin.getLine
    if line.isEmpty then return
    let out := match Json.parse line with
      | .error e => Json.mkObj [("error", Json.str e)]
      | .ok j => match handle j with
        | .ok r => r.toJson
        | .error e => Json.mkObj [("error", Json.str e)]
    stdout.putStrLn out.compress
    loop
  loop
  stdout.flush

end MendeleevLean
