"""Race the PATCHED mendeleev (branch `fix`) against the fixed Lean models.

Run it with the patched interpreter, e.g. `venv-fix-simple/bin/python difftest/fix_simple_diff.py`.
Each seed sends every element x every scale name (plus unknown / None / ""), every
element's inchi and NIST URL, every element x charges -12..Z+2, then random extras.
"""
import os
import random
import sys
import warnings

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from harness import SEEDS, fbits, py_result, run_lean  # noqa: E402
from mendeleev import element  # noqa: E402
from mendeleev.ion import Ion  # noqa: E402

warnings.simplefilter("ignore")
np.seterr(all="ignore")

EXE = "fix_simple_diff"
ELEMS, IONS = {}, {}


def elem(z):
    if z not in ELEMS:
        ELEMS[z] = element(z)
    return ELEMS[z]


def ion(z):
    if z not in IONS:
        IONS[z] = Ion(z, 1)
    return IONS[z]


SCALES = elem(1).electronegativity_scales()
NAMES = SCALES + ["unknown", "Miedema", None, "", "miedema "]


def enc(r):
    if r is None:
        return None
    if isinstance(r, (float, np.floating)):
        return {"num": fbits(float(r))}
    return {"other": type(r).__name__}


def py(req):
    z = req["z"]
    if req["fn"] == "scale":
        return enc(elem(z).electronegativity(scale=req["name"]))
    if req["fn"] == "inchi":
        return [elem(z).inchi, elem(z).nist_webbook_url]
    i = ion(z)
    i.q = req["q"]
    return i.name


def requests(rng, extra):
    reqs = []
    for z in range(1, 119):
        reqs += [{"fn": "scale", "z": z, "name": n} for n in NAMES]
        reqs.append({"fn": "inchi", "z": z})
        nm = elem(z).name
        reqs += [{"fn": "ion", "z": z, "q": q, "name": nm} for q in range(-12, z + 3)]
    for _ in range(extra):
        z = rng.randint(1, 118)
        c = rng.choice(["scale", "inchi", "ion", "ion"])
        if c == "scale":
            reqs.append({"fn": c, "z": z, "name": rng.choice(NAMES)})
        elif c == "inchi":
            reqs.append({"fn": c, "z": z})
        else:
            reqs.append({"fn": c, "z": z, "name": elem(z).name,
                         "q": rng.choice([rng.randint(-200, z + 5), rng.randint(-5, 5), -z, 2 * z])})
    return reqs


def main(extra=20_000):
    bad = total = 0
    for seed in SEEDS:
        rng = random.Random(seed)
        reqs = requests(rng, extra)
        for req, got in zip(reqs, run_lean(EXE, reqs)):
            want = py_result(py, req)
            if got != want:
                bad += 1
                if bad <= 5:
                    print(f"  seed {seed} {req}\n    lean   {got}\n    python {want}")
        total += len(reqs)
        print(f"{EXE} seed {seed}: {len(reqs)} inputs")
    print(f"{EXE}: {bad} disagreements over {total} inputs")
    return bad


if __name__ == "__main__":
    sys.exit(1 if main(int(sys.argv[1]) if len(sys.argv) > 1 else 20_000) else 0)
