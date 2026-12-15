"""Race the PATCHED mendeleev slater_screening against MendeleevLean.Fixes.Slater.

Run with the python that has the patched mendeleev (branch `fix`) installed.
"""
import random
import sys

from harness import fbits, race, SEEDS
from econf_diff import REAL, conf_string
from mendeleev.econf import ElectronicConfiguration


def gen(rng):
    # real configurations half of the time, so the lanthanides and actinides are well covered
    conf = rng.choice(REAL) if rng.random() < 0.5 else conf_string(rng)
    return {
        "conf": conf,
        "n": rng.choice([1, 2, 3, 4, 5, 6, 7, rng.randint(-1, 9)]),
        "o": rng.choice(["s", "p", "d", "f", "s", "p", "d", "f", "g", "x", ""]),
        "alle": rng.random() < 0.4,
    }


def py(req):
    return fbits(ElectronicConfiguration(req["conf"]).slater_screening(req["n"], req["o"], req["alle"]))


if __name__ == "__main__":
    n = int(sys.argv[1]) if len(sys.argv) > 1 else 20_000
    sys.exit(1 if race("fix_slater_diff", gen, py, n=n, seeds=SEEDS) else 0)
