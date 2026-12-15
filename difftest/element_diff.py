"""Race MendeleevLean.Element against mendeleev.models (Element / Isotope / units).

Two kinds of inputs, both sent to the Lean model as plain data:
  * REAL: every element, every isotope, every registered unit attribute of every class.
    The data the Python code reads (attribute values, isotope lists, ...) is read off
    the real objects, and the Python answer comes from the real library call.
  * SYNTHETIC: random isotope lists, phase-transition lists (None values, ties, empty
    lists, values around the 1% isclose boundary), random attribute kinds, odd strings.
    The real unbound functions of mendeleev are called on small stand-in objects.
"""
import builtins
import collections
import math
import random
import struct
import sys
import warnings
from types import SimpleNamespace

import numpy as np

from harness import SEEDS, fbits, py_result, run_lean
from mendeleev import element
import mendeleev.models as M
from mendeleev.db import get_session
from mendeleev.models import UNIT_CACHE, UnitMixin, ureg

warnings.simplefilter("ignore")

Element, Isotope = M.Element, M.Isotope
SCALES = element("H").electronegativity_scales()
# the attribute that `scales[name]` reads in models.py:708-724
SCALE_ATTR = {n: ("en_" if n in ("gunnarsson-lundqvist", "miedema", "robles-bartolotti") else "electronegativity_")
              + n.replace("-", "_") for n in SCALES}
EXC = ["TypeError", "ValueError", "KeyError", "ZeroDivisionError", "AttributeError"]


def fb(x):
    return None if x is None else fbits(x)


def enc_val(r):
    "Encode a Python return value the way the Lean `Val` is encoded."
    if r is None:
        return None
    if isinstance(r, (float, np.floating)):
        return {"num": fbits(float(r))}
    return {"other": type(r).__name__}


def enc_thunk(f):
    return lambda: enc_val(f())


def val_to_py(v):
    if v is None:
        return None
    if "num" in v:
        return struct.unpack("<d", struct.pack("<Q", v["num"]))[0]
    return {"dict": {}, "ndarray": np.array([0.5]), "list": [1.0]}[v["other"]]


# ---------------------------------------------------------------- electronegativity dispatch
class FakeScales:
    electronegativity_scales = Element.electronegativity_scales
    electronegativity = Element.electronegativity


def make_scales_fake(kinds):
    f = FakeScales()
    for n, k in kinds.items():
        if "m" in k:
            m = k["m"]
            if "exc" in m:
                def meth(_c=getattr(builtins, m["exc"]), **kw):
                    raise _c("x")
            else:
                def meth(_r=val_to_py(m["ok"]), **kw):
                    return _r
            setattr(f, SCALE_ATTR[n], meth)
        else:
            v = k["v"]
            setattr(f, SCALE_ATTR[n], None if v is None else struct.unpack("<d", struct.pack("<Q", v))[0])
    return f


def real_kinds(el):
    kinds = {}
    for n in SCALES:
        v = getattr(el, SCALE_ATTR[n])
        if callable(v):
            try:
                kinds[n] = {"m": {"ok": enc_val(v())}}
            except Exception as e:
                kinds[n] = {"m": {"exc": type(e).__name__}}
        else:
            kinds[n] = {"v": fb(v)}
    return kinds


def enc_scale_get(f, name):
    r = f.electronegativity_scales(name=name)
    if isinstance(r, list):
        return {"names": r}
    if callable(r):
        return {"callable": True}
    return {"stored": fb(r)}


def scale_tests(f, kinds, names):
    out = []
    for name in names:
        out.append(({"fn": "scales_get", "name": name, "kinds": kinds},
                    lambda f=f, name=name: enc_scale_get(f, name), "scales_get"))
        out.append(({"fn": "electronegativity", "scale": name, "kinds": kinds},
                    enc_thunk(lambda f=f, name=name: f.electronegativity(scale=name)), "electronegativity"))
    return out


# ---------------------------------------------------------------- misc fakes
def fget(cls, name):
    return cls.__dict__[name].fget


class FakeMN:
    mass_number = property(fget(Element, "mass_number"))
    neutrons = property(fget(Element, "neutrons"))
    protons = property(fget(Element, "protons"))


class FakePT:
    boiling_point = property(Element.boiling_point.fget)
    melting_point = property(Element.melting_point.fget)


class FakeSym:
    inchi = property(fget(Element, "inchi"))
    nist_webbook_url = property(Element.nist_webbook_url.fget)


class FakeOx:
    oxidation_states = Element.oxidation_states


def with_warn(f):
    "Run f; return [value, warned]."
    with warnings.catch_warnings(record=True) as w:
        warnings.simplefilter("always")
        r = f()
    return [fb(r), bool(w)]


def real_tests():
    "All real-object tests (independent of the seed)."
    T = []
    els = [element(z) for z in range(1, 119)]
    odd = ["", None, "bogus", "Pauling", "PAULING", " allen", "allen ", "gunnarsson_lundqvist", "li-xue"]
    for el in els:
        kinds = real_kinds(el)
        T += scale_tests(el, kinds, list(SCALES) + odd)
        T += scale_tests(el, kinds, [None])
        isos = [[i.mass_number, fb(i.abundance)] for i in el.isotopes]
        base = {"aw": fb(el.atomic_weight), "isos": isos}
        T.append(({"fn": "mass_number", **base}, lambda el=el: el.mass_number, "mass_number"))
        T.append(({"fn": "neutrons", **base, "z": el.atomic_number}, lambda el=el: el.neutrons, "neutrons"))
        pts_b = [fb(p.boiling_point) for p in el.phase_transitions]
        pts_m = [fb(p.melting_point) for p in el.phase_transitions]
        T.append(({"fn": "point", "pts": pts_b}, lambda el=el: with_warn(lambda: el.boiling_point), "point"))
        T.append(({"fn": "point", "pts": pts_m}, lambda el=el: with_warn(lambda: el.melting_point), "point"))
        T.append(({"fn": "inchi", "symbol": el.symbol}, lambda el=el: [el.inchi, el.nist_webbook_url], "inchi"))
        states = [[o.oxidation_state, o.category] for o in el._oxidation_states]
        for cat in ["main", "extended", "all", "", None, "Main", "none"]:
            T.append(({"fn": "ox", "category": cat, "states": states},
                      lambda el=el, cat=cat: el.oxidation_states(cat) if cat is not None else el.oxidation_states(None),
                      "ox"))
        for iso in el.isotopes:
            T.append(({"fn": "is_stable", "rad": bool(iso.is_radioactive)}, lambda iso=iso: iso.is_stable, "is_stable"))
    T += real_unit_tests(els)
    return T


def kind_of(obj, attr):
    "Classify getattr(obj, attr) the way the Lean `AttrKind` does."
    try:
        v = getattr(obj, attr)
    except AttributeError:
        return {"k": "missing"}
    except Exception as e:
        return {"k": "raises", "c": type(e).__name__}
    if v is None:
        return {"k": "none"}
    if callable(v):
        return {"k": "method"}
    if isinstance(v, (int, float)) and not isinstance(v, bool):
        return {"k": "num", "v": fbits(float(v))}
    if isinstance(v, str):
        return {"k": "str", "s": v}
    return None  # something the model does not cover (list, ...)


def enc_unit(obj, name, unit):
    q = getattr(obj, name)
    if q is None:
        return None
    ok = q.units == ureg(unit).units
    if isinstance(q.magnitude, str):
        return {"qs": q.magnitude, "unit": unit if ok else "MISMATCH " + str(q.units)}
    return {"q": fbits(float(q.magnitude)), "unit": unit if ok else "MISMATCH " + str(q.units)}


def real_unit_tests(els):
    rng = random.Random(0)
    session = get_session()
    objs = {
        "Element": els,
        "Isotope": [i for e in els for i in e.isotopes],
        "PhaseTransition": [p for e in els for p in e.phase_transitions],
    }
    for c in (M.IonicRadius, M.IonizationEnergy, M.ScatteringFactor):
        rows = session.query(c).all()
        objs[c.__name__] = rows if len(rows) < 6000 else rng.sample(rows, 1500)
    T = []
    skipped = collections.Counter()
    for (cls, attr), unit in UNIT_CACHE.items():
        for o in objs[cls]:
            k = kind_of(o, attr)
            if k is None:
                skipped[(cls, attr)] += 1
                continue
            name = attr + "_u"
            T.append(({"fn": "unit", "name": name, "kind": k, "unit": unit},
                      lambda o=o, name=name, unit=unit: enc_unit(o, name, unit), "unit"))
    # attributes with NO registered unit, plus junk names, on every element
    extra = [a for a in dir(Element) if not a.startswith("_")]
    for el in els[::7]:
        for attr in extra + ["nope", "", "u"]:
            for name in (attr + "_u", attr):
                k = kind_of(el, attr) or {"k": "none"}
                if name == attr and k["k"] != "missing":
                    continue  # a real attribute never reaches __getattr__
                unit = UNIT_CACHE.get(("Element", attr))
                T.append(({"fn": "unit", "name": name, "kind": k, "unit": unit},
                          lambda el=el, name=name, unit=unit: enc_unit(el, name, unit) if unit else getattr(el, name),
                          "unit"))
    if skipped:
        print("  (skipped uncovered attribute kinds:", dict(skipped), ")")
    return T


# ---------------------------------------------------------------- synthetic inputs
UNITS = sorted(set(UNIT_CACHE.values()))


def rfloat(rng, pool=(0.0, -0.0, 1.0, 50.5, 99.9, 99.9)):
    r = rng.random()
    if r < 0.3:
        return rng.choice(pool)
    if r < 0.4:
        return rng.choice([float("nan"), float("inf"), -float("inf"), 1e300, -1e300, 1e-300, 2.0 ** 70 + 1024])
    return rng.uniform(-10, 300) if rng.random() < 0.7 else rng.uniform(0, 100)


def gen_iso_list(rng):
    n = rng.choice([0, 0, 1, 2, 3, 4, 6])
    return [(rng.randint(-5, 300) if rng.random() < 0.9 else rng.choice([0, 10 ** 20]),
             None if rng.random() < 0.35 else rfloat(rng)) for _ in range(n)]


def gen_pt_value(rng, base):
    r = rng.random()
    if r < 0.2:
        return None
    if r < 0.3:
        return rng.choice([0.0, -0.0, 1.0, float("inf"), float("nan"), -5.0])
    return base


def gen_pts(rng):
    n = rng.choice([0, 1, 1, 2, 2, 2, 3, 4])
    a = rng.uniform(0, 5000)
    out = []
    for i in range(n):
        base = a
        r = rng.random()
        if r < 0.3:
            base = a * (1 + rng.choice([0.01, -0.01, 0.0099, 0.0101, 0.005, 0.02, 1 / 99, 0.01 / 1.0000001]))
        elif r < 0.5:
            base = a
        elif r < 0.8:
            base = a * rng.uniform(0.5, 2)
        out.append(gen_pt_value(rng, base))
    return out


def gen_symbol(rng):
    pool = "AbCdXyz09 /_.-~%+?#:é中😀\t\\\"'&=<>"
    return "".join(rng.choice(pool) for _ in range(rng.randint(0, 6)))


def gen_kinds(rng):
    kinds = {}
    for n in SCALES:
        r = rng.random()
        if r < 0.45:
            kinds[n] = {"v": fb(rng.choice([None, rng.uniform(0, 5), 0.0]))}
        elif r < 0.55:
            kinds[n] = {"m": {"exc": rng.choice(EXC)}}
        else:
            kinds[n] = {"m": {"ok": rng.choice([None, {"num": fbits(rng.uniform(0, 5))}, {"other": "dict"},
                                                {"other": "ndarray"}, {"other": "list"}])}}
    return kinds


def gen_synth(rng, which):
    if which == "scales":
        kinds = gen_kinds(rng)
        f = make_scales_fake(kinds)
        name = rng.choice(list(SCALES) + [None, "", "x", "Allen", "miedema"])
        return scale_tests(f, kinds, [name])[rng.randint(0, 1)]
    if which in ("mass_number", "neutrons"):
        aw = None if rng.random() < 0.2 else rfloat(rng, (0.0, 55.845, -0.5, 1.9999999999))
        isos = gen_iso_list(rng)
        f = FakeMN()
        f.atomic_weight = aw
        f.atomic_number = rng.randint(0, 120)
        f.isotopes = [SimpleNamespace(mass_number=a, abundance=ab) for a, ab in isos]
        req = {"fn": which, "aw": fb(aw), "isos": [[a, fb(ab)] for a, ab in isos]}
        if which == "neutrons":
            req["z"] = f.atomic_number
        return req, (lambda f=f: f.mass_number) if which == "mass_number" else (lambda f=f: f.neutrons), which
    if which == "point":
        pts = gen_pts(rng)
        f = FakePT()
        f.symbol = "X"
        f.phase_transitions = [SimpleNamespace(boiling_point=p, melting_point=p) for p in pts]
        attr = rng.choice(["boiling_point", "melting_point"])
        return ({"fn": "point", "pts": [fb(p) for p in pts]},
                lambda f=f, attr=attr: with_warn(lambda: getattr(f, attr)), "point")
    if which == "is_stable":
        rad = rng.random() < 0.5
        f = SimpleNamespace(is_radioactive=rad)
        return ({"fn": "is_stable", "rad": rad}, lambda f=f: fget(Isotope, "is_stable")(f), "is_stable")
    if which == "inchi":
        s = gen_symbol(rng)
        f = FakeSym()
        f.symbol = s
        return ({"fn": "inchi", "symbol": s}, lambda f=f: [f.inchi, f.nist_webbook_url], "inchi")
    if which == "ox":
        states = [(rng.randint(-8, 9), rng.choice(["main", "extended", "main", None, "other"])) for _ in range(rng.randint(0, 8))]
        f = FakeOx()
        f._oxidation_states = [SimpleNamespace(oxidation_state=s, category=c) for s, c in states]
        cat = rng.choice(["main", "extended", "all", "all", "Main", "", None, "x"])
        return ({"fn": "ox", "category": cat, "states": [list(s) for s in states]},
                lambda f=f, cat=cat: f.oxidation_states(cat), "ox")
    if which == "unit":
        attr = rng.choice(["mass", "x", "hardness", "u", "value_u", "v_"])
        name = rng.choice([attr + "_u"] * 6 + [attr + "_u_", "_u", "other_u", "zzz"])
        target = name[:-2] if name.endswith("_u") else None
        k = rng.choice(["missing", "none", "method", "num", "num", "raises", "str"])
        if target != attr:
            k = "missing"  # the stand-in object only has the attribute `attr`
        kind = {"k": k}
        ns = {}
        if k == "num":
            v = rfloat(rng)
            kind["v"] = fbits(v)
            ns[attr] = v
        elif k == "str":
            v = rng.choice(["<10", "10–30", ">30", "abc"])
            kind["s"] = v
            ns[attr] = v
        elif k == "none":
            ns[attr] = None
        elif k == "method":
            ns[attr] = lambda self: 1.0
        elif k == "raises":
            c = rng.choice(EXC)
            kind["c"] = c

            def getter(self, _c=getattr(builtins, c)):
                raise _c("x")
            ns[attr] = property(getter)
        unit = rng.choice([None] + UNITS)
        ns["get_unit"] = lambda self, a, unit=unit: unit
        obj = type("FakeU", (UnitMixin,), ns)()
        if unit is None:
            return ({"fn": "unit", "name": name, "kind": kind, "unit": None}, lambda o=obj, n=name: getattr(o, n), "unit")
        return ({"fn": "unit", "name": name, "kind": kind, "unit": unit},
                lambda o=obj, n=name, u=unit: enc_unit(o, n, u), "unit")
    raise ValueError(which)


SYNTH = ["scales", "mass_number", "neutrons", "point", "is_stable", "inchi", "ox", "unit"]


def run(tests, label, show):
    reqs = [t[0] for t in tests]
    lean = run_lean("element_diff", reqs)
    bad = 0
    per = collections.Counter()
    badper = collections.Counter()
    for (req, thunk, fn), got in zip(tests, lean):
        per[fn] += 1
        want = py_result(lambda _: thunk(), None)
        if got != want:
            bad += 1
            badper[fn] += 1
            if bad <= show:
                print(f"  {label} {str(req)[:300]}\n    lean   {got}\n    python {want}")
    return bad, per, badper


def main(n=20_000):
    if len(sys.argv) > 1:
        n = int(sys.argv[1])
    total = 0
    real = real_tests()
    for seed in SEEDS:
        rng = random.Random(seed)
        synth = [gen_synth(rng, rng.choice(SYNTH)) for _ in range(n)]
        bad, per, badper = run(real + synth, f"seed {seed}", 6)
        total += bad
        print(f"element_diff seed {seed}: {len(real)} real + {len(synth)} synthetic inputs, {bad} disagreements")
        if seed == SEEDS[0]:
            print("  per function:", {k: f"{v - badper[k]}/{v}" for k, v in sorted(per.items())})
    print(f"element_diff: {total} disagreements")
    sys.exit(1 if total else 0)


if __name__ == "__main__":
    main()
