"Race MendeleevLean.Electronegativity against mendeleev (electronegativity.py, models.py, deltaN)."
import json
import math
import os
import random
import sys
import types
from contextlib import contextmanager

import numpy as np

import harness as h
from harness import fbits, frombits

import mendeleev.mendeleev as mm
import mendeleev.models as models
from mendeleev import element
from mendeleev.electronegativity import (
    allred_rochow, cottrell_sutton, generic, gordy, interpolate_property, li_xue,
    martynov_batsanov, mulliken, n_effective, nagle, sanderson)
from mendeleev.models import Element

NAN_BITS = 0x7FF8000000000000
INF = float("inf")


def fb(x):
    "Float (or NumPy scalar) -> bit pattern, NaN canonicalised like the Lean driver."
    x = float(x)
    return NAN_BITS if math.isnan(x) else fbits(x)


def ofb(x):
    return None if x is None else fb(x)


def fr(b):
    return None if b is None else frombits(b)


# ---------------------------------------------------------------- real element data
_REAL = {}


def real(z):
    if z not in _REAL:
        e = element(z)
        ie = [[d, ofb(v)] for d, v in e.ionenergies.items()]
        radii = [[r.charge, r.coordination, r.spin, ofb(r.ionic_radius), ofb(r.crystal_radius)]
                 for r in e.ionic_radii]
        _REAL[z] = dict(
            e=e, ie=ie, ea=ofb(e.electron_affinity), zeff=ofb(e.zeff()),
            radius=ofb(e.covalent_radius_pyykko), pol=ofb(e.dipole_polarizability),
            nv=e.nvalence(), nvs=e.nvalence(method="simple"), max_n=e.ec.max_n(), radii=radii)
    return _REAL[z]


NOBLE_ROWS = [[int(z), ofb(r)] for z, r in models.fetch_by_group(
    ["atomic_number", "covalent_radius_pyykko"], 18)]

# ---------------------------------------------------------------- generators
AWKWARD = [0.0, -0.0, 1.0, -1.0, 0.5, 2.0, 3.0, 5e-324, -5e-324, 1e-300, 1e300, -1e300,
           1e155, -1e155, 1e103, INF, -INF, float("nan")]


def val(rng, lo=0.01, hi=1000.0):
    r = rng.random()
    if r < 0.12:
        return rng.choice(AWKWARD)
    if r < 0.2:
        return -rng.uniform(lo, hi)
    if r < 0.5:
        return math.exp(rng.uniform(math.log(lo), math.log(hi)))
    return rng.uniform(lo, hi)


def oval(rng, **kw):
    return None if rng.random() < 0.15 else val(rng, **kw)


def syn_ie(rng):
    k = rng.choice([0, 1, 2, 3, 4, 6, 8, 10])
    out = []
    for d in range(1, k + 1):
        if rng.random() < 0.1:
            continue
        v = None if rng.random() < 0.08 else (val(rng, 1, 600) if rng.random() < 0.4 else rng.uniform(3, 300))
        out.append([d, ofb(v)])
    rng.shuffle(out)
    return out


def charge(rng):
    return rng.choice([0, 0, 0, 1, 2, 3, -1, rng.randint(-3, 9)])


def gen_zel(rng):
    "Either a real element (z given) or synthetic data."
    if rng.random() < 0.5:
        z = rng.randint(1, 118)
        r = real(z)
        return dict(z=z, ie=r["ie"], ea=r["ea"])
    return dict(ie=syn_ie(rng), ea=ofb(oval(rng, lo=0.01, hi=4.0)))


def gen_interp(rng):
    n = rng.choice([0, 1, 2, 3, 3, 4, 5, 7, 12])
    base = rng.randint(-50, 50)
    xs = sorted(rng.sample(range(base, base + 150), n))
    if rng.random() < 0.3:
        xs = [x + 0.5 for x in xs]
    ys = [rng.choice([None] * 1 + [rng.uniform(-500, 500)] * 12) if rng.random() < 0.05 else
          (rng.choice([0.0, 1e-3, 100.0, -3.0, rng.randint(0, 200) + 0.0]) if rng.random() < 0.15 else rng.uniform(-500, 500))
          for _ in xs]
    r = rng.random()
    if r < 0.05:
        x = float("nan")
    elif xs and r < 0.3:
        x = rng.choice(xs) + 0.0
    elif xs and r < 0.6:
        x = rng.uniform(xs[0], xs[-1])
    else:
        x = rng.uniform(-80, 220)
    if n == 1 and x == x and x != xs[0]:
        x = xs[0] + 0.0
    return {"fn": "interpolate", "x": fb(x), "xs": [fb(v) for v in xs], "ys": [ofb(v) for v in ys]}


FNS = [
    "n_effective", "interpolate", "allred_rochow", "cottrell_sutton", "gordy", "generic",
    "li_xue", "martynov_batsanov", "mulliken", "nagle", "sanderson", "hardness", "softness",
    "electrophilicity", "mulliken_el", "nagle_el", "martynov_el", "li_xue_el",
    "sanderson_el", "delta_n"]


def gen(rng, fn=None):
    fn = fn or rng.choice(FNS)
    if fn == "n_effective":
        return {"fn": fn, "n": rng.choice([-1, 0, 1, 2, 3, 4, 5, 6, 7, 8, rng.randint(-5, 12)]),
                "source": rng.choice(["slater", "zhang", "zhang", "other", ""])}
    if fn == "interpolate":
        return gen_interp(rng)
    if fn in ("allred_rochow", "cottrell_sutton", "gordy"):
        if rng.random() < 0.3:
            r = real(rng.randint(1, 118))
            return {"fn": fn, "zeff": r["zeff"], "radius": r["radius"]}
        return {"fn": fn, "zeff": ofb(oval(rng, hi=60)), "radius": ofb(oval(rng, hi=300))}
    if fn == "generic":
        return {"fn": fn, "zeff": ofb(oval(rng, hi=60)), "radius": ofb(oval(rng, hi=300)),
                "rpow": fb(rng.choice([1.0, 2.0, 0.5, -1.0, val(rng, 0.1, 4)])),
                "apow": fb(rng.choice([1.0, 2.0, 0.5, 1 / 3, val(rng, 0.1, 4)]))}
    if fn == "li_xue":
        return {"fn": fn, "ie": ofb(oval(rng, hi=800)), "radius": ofb(oval(rng, hi=300)),
                "n": rng.choice([0, 1, 2, 3, 4, 5, 6, 7, 8, rng.randint(-2, 10)])}
    if fn == "martynov_batsanov":
        n = rng.choice([0, 1, 2, 3, 5, 7, 8, 9, 15, 16, 17, 33, 100, 127, 128, 129, 200, 257, 300])
        mk = rng.choice([0, 0, 1, 2])
        vals = []
        for _ in range(n):
            vals.append(rng.uniform(0.1, 5000) if mk == 0 else (val(rng, 1, 3000) if mk == 1 else rng.uniform(5, 25)))
        return {"fn": fn, "ies": [fb(v) for v in vals]}
    if fn == "mulliken":
        return {"fn": fn, "ie": ofb(oval(rng, hi=30)), "ea": ofb(oval(rng, hi=4)), "miz": rng.random() < 0.5}
    if fn == "nagle":
        return {"fn": fn, "nv": rng.choice([0, 1, 2, 3, 5, 8, 18, -2, rng.randint(-5, 30)]),
                "pol": fb(val(rng, 0.1, 500))}
    if fn == "sanderson":
        return {"fn": fn, "kind": rng.choice(["float", "np", "array"]),
                "ng": fb(val(rng, 1, 300)), "radius": ofb(oval(rng, hi=300))}
    if fn in ("hardness", "softness"):
        d = gen_zel(rng)
        d.update(fn=fn, charge=charge(rng))
        return d
    if fn == "electrophilicity":
        d = gen_zel(rng)
        d.update(fn=fn)
        return d
    if fn == "mulliken_el":
        d = gen_zel(rng)
        d.update(fn=fn, charge=charge(rng), miz=rng.random() < 0.5)
        return d
    if fn == "nagle_el":
        if rng.random() < 0.5:
            z = rng.randint(1, 118)
            r = real(z)
            return {"fn": fn, "z": z, "nv": r["nv"], "pol": r["pol"]}
        return {"fn": fn, "nv": rng.choice([0, 1, 2, 5, 8, rng.randint(-3, 20)]), "pol": ofb(oval(rng, hi=500))}
    if fn == "martynov_el":
        if rng.random() < 0.5:
            z = rng.randint(1, 118)
            r = real(z)
            return {"fn": fn, "z": z, "ie": r["ie"], "nv": r["nvs"]}
        return {"fn": fn, "ie": syn_ie(rng), "nv": rng.choice([0, 1, 2, 3, 4, 5, 8, -1])}
    if fn == "li_xue_el":
        ch = rng.choice([1, 2, 3, 4, -1, 0, "x", rng.randint(-2, 6)])
        rad = rng.choice(["crystal_radius", "crystal_radius", "ionic_radius", "other"])
        if rng.random() < 0.55:
            z = rng.randint(1, 118)
            r = real(z)
            return {"fn": fn, "z": z, "ie": r["ie"], "radii": r["radii"], "max_n": r["max_n"],
                    "charge": ch, "radius": rad}
        radii = []
        for _ in range(rng.choice([0, 1, 2, 3, 5])):
            radii.append([rng.choice([1, 2, 3, 4]), rng.choice(["IV", "VI", "VIII"]),
                          rng.choice([None, "HS", "LS"]), ofb(oval(rng, hi=250)), ofb(oval(rng, hi=250))])
        return {"fn": fn, "ie": syn_ie(rng), "radii": radii, "max_n": rng.choice([0, 1, 2, 3, 4, 5, 6, 7, 8]),
                "charge": ch, "radius": rad}
    if fn == "sanderson_el":
        if rng.random() < 0.6:
            z = rng.randint(1, 118)
            r = real(z)
            return {"fn": fn, "z": z, "real": True, "radius": r["radius"], "rows": NOBLE_ROWS}
        n = rng.choice([0, 2, 3, 7])
        zs = sorted(rng.sample(range(2, 119), n))
        rows = [[z, ofb(None if rng.random() < 0.05 else rng.uniform(30, 200))] for z in zs]
        return {"fn": fn, "z": rng.randint(1, 119), "radius": ofb(oval(rng, hi=250)), "rows": rows}
    if fn == "delta_n":
        d = {"fn": fn, "c1": charge(rng), "c2": charge(rng), "miz": rng.random() < 0.5}
        for k in ("1", "2"):
            g = gen_zel(rng)
            d["ie" + k], d["ea" + k] = g["ie"], g["ea"]
            if "z" in g:
                d["z" + k] = g["z"]
        # the database lookup costs ~90 ms, so only 1% of real-real pairs use the real deltaN
        d["db"] = rng.random() < 0.01
        return d
    raise AssertionError(fn)


# ---------------------------------------------------------------- the real library
def num(x, approx=False, scale=0.0):
    "Result of a function that may return an ndarray or a NumPy scalar."
    if isinstance(x, np.ndarray):
        assert x.shape == (1,), x.shape
        return {"kind": "array", "v": fb(x[0]), "approx": False}
    if isinstance(x, np.generic):
        return {"kind": "scalar", "v": fb(x), "approx": approx, "scale": scale}
    return ofb(x)


def stub(req):
    ie = {d: fr(v) for d, v in req["ie"]}
    s = types.SimpleNamespace(ionenergies=ie, electron_affinity=fr(req.get("ea")))
    return s


def hard(self, charge=0):
    return Element.__dict__["hardness"].func(self, charge=charge)


def obj(req):
    "The real Element when `z` is given, else a stub carrying the request's data."
    if "z" in req:
        return real(req["z"])["e"]
    s = stub(req)
    s.hardness = lambda charge=0: hard(s, charge)
    return s


def ext_scale(x, xs, ys):
    "Magnitude used for the tolerance of extrapolated values."
    x = float(x)
    sl = (list(zip(xs, ys))[:3] if x < min(xs) else list(zip(xs, ys))[-3:])
    sy = max(abs(y) for _, y in sl)
    span = (max(a for a, _ in sl) - min(a for a, _ in sl)) or 1.0
    xm = sum(a for a, _ in sl) / len(sl)
    return sy * (1 + abs(x - xm) / span) + 1.0


def py(req):
    fn = req["fn"]
    if fn == "n_effective":
        return ofb(n_effective(req["n"], req["source"]))
    if fn == "interpolate":
        x, xs, ys = fr(req["x"]), [fr(v) for v in req["xs"]], [fr(v) for v in req["ys"]]
        r = interpolate_property(x, xs, ys)
        sc = ext_scale(x, xs, ys) if isinstance(r, np.generic) else 0.0
        return num(r, approx=True, scale=sc)
    if fn in ("allred_rochow", "cottrell_sutton", "gordy"):
        f = {"allred_rochow": allred_rochow, "cottrell_sutton": cottrell_sutton, "gordy": gordy}[fn]
        return fb(f(fr(req["zeff"]), fr(req["radius"])))
    if fn == "generic":
        return fb(generic(fr(req["zeff"]), fr(req["radius"]), fr(req["rpow"]), fr(req["apow"])))
    if fn == "li_xue":
        return fb(li_xue(fr(req["ie"]), fr(req["radius"]), req["n"]))
    if fn == "martynov_batsanov":
        return fb(martynov_batsanov([fr(v) for v in req["ies"]]))
    if fn == "mulliken":
        return ofb(mulliken(fr(req["ie"]), fr(req["ea"]), missing_is_zero=req["miz"]))
    if fn == "nagle":
        return fb(nagle(req["nv"], fr(req["pol"])))
    if fn == "sanderson":
        ng = fr(req["ng"])
        arg = {"float": ng, "np": np.float64(ng), "array": np.array([ng])}[req["kind"]]
        return num(sanderson(fr(req["radius"]), arg)) if req["kind"] != "float" else fb(sanderson(fr(req["radius"]), arg))
    if fn == "hardness":
        return ofb(Element.__dict__["hardness"].func(obj(req), charge=req["charge"]))
    if fn == "softness":
        o = obj(req)
        return ofb(Element.__dict__["softness"].func(o, charge=req["charge"]))
    if fn == "electrophilicity":
        return ofb(Element.electrophilicity(obj(req)))
    if fn == "mulliken_el":
        return ofb(Element.electronegativity_mulliken(obj(req), charge=req["charge"], missing_is_zero=req["miz"]))
    if fn == "nagle_el":
        if "z" in req:
            return ofb(real(req["z"])["e"].electronegativity_nagle())
        s = types.SimpleNamespace(dipole_polarizability=fr(req["pol"]))
        s.nvalence = lambda method=None: req["nv"]
        return ofb(Element.electronegativity_nagle(s))
    if fn == "martynov_el":
        if "z" in req:
            return ofb(real(req["z"])["e"].electronegativity_martynov_batsanov())
        s = stub(req)
        s.nvalence = lambda method=None: req["nv"]
        return ofb(Element.electronegativity_martynov_batsanov(s))
    if fn == "li_xue_el":
        ch = req["charge"]
        if "z" in req:
            d = real(req["z"])["e"].electronegativity_li_xue(charge=ch, radius=req["radius"])
        else:
            s = stub(req)
            s.ec = types.SimpleNamespace(max_n=lambda: req["max_n"])
            s.ionic_radii = [types.SimpleNamespace(charge=c, coordination=co, spin=sp,
                                                   ionic_radius=fr(i), crystal_radius=fr(cr))
                             for c, co, sp, i, cr in req["radii"]]
            d = Element.electronegativity_li_xue(s, charge=ch, radius=req["radius"])
        return [[k[0], k[1], fb(v)] for k, v in d.items()]
    if fn == "sanderson_el":
        if req.get("real"):
            r = real(req["z"])["e"].electronegativity_sanderson()
            xs, ys = [a for a, _ in NOBLE_ROWS], [fr(b) for _, b in NOBLE_ROWS]
            z = req["z"]
        else:
            s = types.SimpleNamespace(atomic_number=req["z"], covalent_radius_pyykko=fr(req["radius"]))
            saved = models.fetch_by_group
            models.fetch_by_group = lambda props, group=18: [(a, fr(b)) for a, b in req["rows"]]
            try:
                r = Element.electronegativity_sanderson(s)
            finally:
                models.fetch_by_group = saved
            xs, ys = [a for a, _ in req["rows"]], [fr(b) for _, b in req["rows"]]
            z = req["z"]
        rad = fr(req["radius"])
        sc = 0.0
        if isinstance(r, np.generic):
            sc = float(np.float64(ext_scale(z, xs, ys) / abs(rad)) ** 3) if rad else 0.0
        return num(r, approx=True, scale=sc)
    if fn == "delta_n":
        return ofb(delta_n(req))
    raise AssertionError(fn)


@contextmanager
def patched_db(req):
    "Make mendeleev.deltaN read the two synthetic elements instead of the database."
    els = {}
    for k, a in (("1", 1001), ("2", 1002)):
        s = types.SimpleNamespace(ionenergies={d: fr(v) for d, v in req["ie" + k]},
                                  electron_affinity=fr(req["ea" + k]))
        s.hardness = lambda charge=0, s=s: hard(s, charge)
        s.electronegativity_mulliken = (lambda charge=0, missing_is_zero=False, s=s:
                                        Element.electronegativity_mulliken(s, charge=charge, missing_is_zero=missing_is_zero))
        els[a] = s

    class Q:
        def __init__(self): self.a = None
        def filter(self, cond):
            self.a = cond.right.value
            return self
        def one(self): return els[self.a]

    class Sess:
        def __enter__(self): return self
        def __exit__(self, *a): return False
        def query(self, _): return Q()

    saved = (mm.ids_to_attr, mm.get_session)
    mm.ids_to_attr = lambda ids, attr: list(ids)
    mm.get_session = lambda: Sess()
    try:
        yield (1001, 1002)
    finally:
        mm.ids_to_attr, mm.get_session = saved


def delta_n(req):
    if "z1" in req and "z2" in req and req["db"]:
        return mm.deltaN(req["z1"], req["z2"], req["c1"], req["c2"], req["miz"])
    # at least one side synthetic: patch the DB for both, giving real sides their real data
    with patched_db(dict(req, **{k: v for k, v in (
            [("ie1", real(req["z1"])["ie"]), ("ea1", real(req["z1"])["ea"])] if "z1" in req else []) +
            ([("ie2", real(req["z2"])["ie"]), ("ea2", real(req["z2"])["ea"])] if "z2" in req else [])})) as (a, b):
        return mm.deltaN(a, b, req["c1"], req["c2"], req["miz"])


# ---------------------------------------------------------------- race with tolerance for polyfit
def same(got, want):
    "Exact bit equality, except values from the polyfit branch (flagged approx) agree to 1e-9."
    if isinstance(want, dict) and "ok" in want and isinstance(want["ok"], dict) and want["ok"].get("approx"):
        w = dict(want["ok"])
        scale = w.pop("scale")
        g = got.get("ok")
        if not isinstance(g, dict) or g.get("kind") != w["kind"] or g.get("approx") != w["approx"]:
            return False
        a, b = frombits(g["v"]), frombits(w["v"])
        if g["v"] == w["v"]:
            return True
        if math.isfinite(a) and math.isfinite(b):
            return abs(a - b) <= 1e-9 * (abs(a) + abs(b)) + 1e-9 * scale
        return False
    if isinstance(want, dict) and isinstance(want.get("ok"), dict):
        w = dict(want["ok"])
        w.pop("scale", None)
        want = {"ok": w}
    return got == want


def race_fn(fn, n, seeds=h.SEEDS, show=4):
    "Race one function: n requests per seed.  Returns (inputs, disagreements, report lines)."
    bad, total, lines = 0, 0, []
    for seed in seeds:
        rng = random.Random(seed)
        reqs = [gen(rng, fn) for _ in range(n)]
        lean = h.run_lean("en_diff", reqs)
        for req, got in zip(reqs, lean):
            want = h.py_result(py, req)
            total += 1
            if not same(got, want):
                bad += 1
                if bad <= show:
                    lines.append(f"  [{fn}] seed {seed} {json.dumps(req)[:500]}\n    lean   {got}\n    python {want}")
    return fn, total, bad, lines


def race(n, fns=None, show=4):
    from multiprocessing import Pool
    fns = fns or FNS
    with Pool(min(len(fns), os.cpu_count() or 4)) as pool:
        out = pool.starmap(race_fn, [(f, n) for f in fns])
    bad = 0
    for fn, total, b, lines in out:
        print(f"  {fn:20s} {total:7d} inputs ({n} per seed x {len(h.SEEDS)} seeds) {b} disagreements")
        for l in lines:
            print(l)
        bad += b
    print(f"en_diff: {bad} disagreements")
    return bad


if __name__ == "__main__":
    n = int(sys.argv[1]) if len(sys.argv) > 1 else 20_000
    fns = sys.argv[2].split(",") if len(sys.argv) > 2 else None
    sys.exit(1 if race(n, fns) else 0)
