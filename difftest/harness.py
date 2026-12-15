"""Race a Lean model against the real mendeleev on random inputs.

Each test module defines `gen(rng) -> dict` (one request, with "fn") and
`py(req) -> value` (the real mendeleev answer). Floats are compared bit for bit.
"""
import json
import os
import random
import struct
import subprocess
import sys
import warnings

warnings.simplefilter("ignore")

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BIN = os.path.join(ROOT, "lean", ".lake", "build", "bin")
SEEDS = (1, 2, 3)


def fbits(x: float) -> int:
    "IEEE-754 bit pattern of a float, the way the Lean side sends it."
    return struct.unpack("<Q", struct.pack("<d", float(x)))[0]


def frombits(n: int) -> float:
    return struct.unpack("<d", struct.pack("<Q", n))[0]


def py_result(fn, req):
    try:
        return {"ok": fn(req)}
    except Exception as e:  # the model predicts the exception class
        return {"exc": type(e).__name__}


def run_lean(exe, reqs):
    data = "".join(json.dumps(r) + "\n" for r in reqs)
    out = subprocess.run([os.path.join(BIN, exe)], input=data, capture_output=True, text=True, check=True)
    return [json.loads(line) for line in out.stdout.splitlines()]


def race(exe, gen, py, n=50_000, seeds=SEEDS, show=5):
    "Return the number of disagreements over all seeds and print the first few."
    bad = 0
    for seed in seeds:
        rng = random.Random(seed)
        reqs = [gen(rng) for _ in range(n)]
        lean = run_lean(exe, reqs)
        for req, got in zip(reqs, lean):
            want = py_result(py, req)
            if got != want:
                bad += 1
                if bad <= show:
                    print(f"  seed {seed} {req}\n    lean   {got}\n    python {want}")
        print(f"{exe} seed {seed}: {n} inputs")
    print(f"{exe}: {bad} disagreements")
    return bad


def main(exe, gen, py, n=50_000):
    if len(sys.argv) > 1:
        n = int(sys.argv[1])
    sys.exit(1 if race(exe, gen, py, n=n) else 0)
