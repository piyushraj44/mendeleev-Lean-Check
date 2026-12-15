"""Race MendeleevLean.Ion (Ion, with_uncertainty, mass_str, oxides) against mendeleev."""
import math
from types import SimpleNamespace

from harness import main, fbits
from mendeleev import element
from mendeleev.ion import Ion
from mendeleev.models import Element, with_uncertainty

_ions, _data = {}, {}


def ion_for(z):
    "One cached Ion per element (building them is slow); `q` is reset per request."
    if z not in _ions:
        e = element(z)
        _ions[z] = Ion(z, 1)
        _data[z] = {
            "z": z, "name": e.name, "sym": e.symbol,
            "ie": [[k, fbits(v)] for k, v in e.ionenergies.items()],
            "radii": [[r.charge, fbits(r.ionic_radius), bool(r.most_reliable)] for r in e.ionic_radii],
        }
    return _ions[z], _data[z]


_ox = {}


def elem_ox(z):
    "Cached (symbol, oxistates): `element(z)` is slow."
    if z not in _ox:
        e = element(z)
        _ox[z] = (e.symbol, list(e.oxistates))
    return _ox[z]


def rfloat(rng, allow_none=True):
    "Floats over 1e-12..1e4 plus awkward ones: powers of ten, 0, -0.0, nan, inf, denormal, None."
    c = rng.random()
    if allow_none and c < 0.08:
        return None
    if c < 0.30:
        k = rng.randint(-20, 6)
        return rng.choice([10.0 ** k, float(f"9.99e{k}"), float(f"1.5e{k}"), float(f"5e{k}"), float(f"9.5e{k}")])
    if c < 0.38:
        return rng.choice([0.0, -0.0, float("nan"), float("inf"), float("-inf"), 5e-324, 1e-300,
                           1e300, 12.0, 100.0, 10.0, 1.0, 0.5, -1.0, 1234.0, -0.0004])
    x = 10.0 ** rng.uniform(-12, 4)
    return -x if rng.random() < 0.2 else x


def gen(rng):
    fn = rng.choice(["ion"] * 5 + ["wu"] * 3 + ["mass", "oxides"])
    if fn == "ion":
        z = rng.randint(1, 118)
        _, d = ion_for(z)
        q = rng.choice([0, 1, -1, 2, 3, z, z + 1, -z, 2 * z, rng.randint(-150, z + 5), rng.randint(-5, 8),
                        rng.randint(1, z), rng.randint(-4, -1)])
        if d["radii"] and rng.random() < 0.4:  # charges that have ionic radii, so the mean is exercised
            q = rng.choice(d["radii"])[0]
        attr = rng.choice(["q", "electrons", "name", "ie", "ea", "symbol", "ip_rel", "ip_all"])
        return {"fn": "ion", "q": q, "attr": attr, **d}
    if fn == "wu":
        return {"fn": "wu", "v": rfloat(rng), "u": rfloat(rng), "digits": rng.choice([5, 5, 0, 3, 8, -1, -3, 12])}
    if fn == "mass":
        return {"fn": "mass", "w": rfloat(rng), "u": rfloat(rng), "rad": rng.random() < 0.5}
    z = rng.randint(1, 118)
    ox = [rng.choice([-2, -1, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, rng.randint(-12, 12), rng.randint(1, 10**6)])
          for _ in range(rng.randint(0, 6))]
    if rng.random() < 0.3:
        ox = list(elem_ox(z)[1])
    return {"fn": "oxides", "sym": elem_ox(z)[0], "ox": ox}


def enc(x):
    return None if x is None else fbits(x)


def dec(b):
    from harness import frombits
    return None if b is None else frombits(b)


def py(req):
    fn = req["fn"]
    if fn == "ion":
        ion, _ = ion_for(req["z"])
        ion.q = req["q"]
        a = req["attr"]
        if a == "q":
            return ion.q
        if a == "electrons":
            return ion.electrons
        if a == "name":
            return ion.name
        if a == "ie":
            return fbits(ion.ie)
        if a == "ea":
            return fbits(ion.ea)
        if a == "symbol":
            return ion.unicode_ion_symbol()
        return fbits(ion.ionic_potential(a == "ip_rel"))
    if fn == "wu":
        return with_uncertainty(dec(req["v"]), dec(req["u"]), req["digits"])
    if fn == "mass":
        me = SimpleNamespace(atomic_weight=dec(req["w"]), atomic_weight_uncertainty=dec(req["u"]),
                             is_radioactive=req["rad"])
        return Element.mass_str(me)
    return Element.oxides(SimpleNamespace(symbol=req["sym"], oxistates=req["ox"]))


def wrap(req):
    # floats travel as bit patterns; convert the request fields the Lean side expects
    return py(req)


def gen2(rng):
    r = gen(rng)
    for k in ("v", "u", "w"):
        if k in r:
            r[k] = enc(r[k])
    return r


if __name__ == "__main__":
    import warnings
    import numpy
    numpy.seterr(all="ignore")
    main("ion_diff", gen2, py, n=20_000)
