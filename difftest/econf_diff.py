"Race MendeleevLean.Econf against mendeleev.econf.ElectronicConfiguration."
from harness import main, fbits
import mendeleev
from mendeleev.econf import ElectronicConfiguration

REAL = [str(mendeleev.element(z).econf) for z in range(1, 119)]
ORBS = "spdfghijk"
CAP = {"s": 2, "p": 6, "d": 10, "f": 14, "g": 18}
AWKWARD = ["", "   ", "1s", "foo", "[He]", "[Xe]6s2", "4f14 5d2", "10s2", "1s2x 2s", "[Zz] 1s1",
           "[Xe", "[xe] 6s2", "1s2 1s1", "2s2 1s2", "1s0", "[He] 1s3", "1s 2s 2p", "0s2 1s2",
           "[Rn] 7s2", "[Kr]", "1x2 2s2", "1s2 [He]", "\t1s2\t2s1 ", "1p6 2d12", "[He] 2s2 2p11",
           "[Ar] 4s2 3d6", "[Ne] 3s2 3p12", "9k3 1s1", "[Xe] 4f14 5d2 6s2 4f3"]


def synthetic(rng):
    parts = []
    r = rng.random()
    if r < 0.5:
        parts.append("[" + rng.choice(["He", "Ne", "Ar", "Kr", "Xe", "Rn"]) + "]")
    elif r < 0.52:
        parts.append("[" + rng.choice(["Og", "H", "Xx"]) + "]")
    for _ in range(rng.randint(0, 6)):
        n = rng.choice([1, 2, 3, 4, 5, 6, 7, 7, 8, rng.randint(0, 9)])
        o = rng.choice("spdf" * 3 + ORBS)
        e = rng.randint(0, CAP.get(o, 18) + (3 if rng.random() < 0.15 else 0))
        parts.append(f"{n}{o}" + ("" if rng.random() < 0.1 else str(e)))
    return " ".join(parts)


def conf_string(rng):
    r = rng.random()
    if r < 0.55:
        return rng.choice(REAL)
    if r < 0.9:
        return synthetic(rng)
    return rng.choice(AWKWARD)


def gen(rng):
    conf = conf_string(rng)
    fn = rng.choice(["conf", "to_str", "ne", "max_n", "max_l", "electrons_per_shell", "shell2int",
                     "last_subshell", "nvalence", "spin_occupations", "unpaired", "magmom",
                     "ionize", "sort", "largest_core", "get_valence", "slater", "slater"])
    req = {"fn": fn, "conf": conf}
    if fn == "max_l":
        req["n"] = rng.randint(-1, 8)
    elif fn == "last_subshell":
        req["wrt"] = rng.choice(["order", "aufbau", "order", "aufbau", "Order", "AUFBAU", "other", ""])
    elif fn == "nvalence":
        req["block"] = rng.choice(["s", "p", "d", "f", "d", "f", "g", ""])
        req["period"] = rng.randint(-1, 8)
        req["method"] = rng.choice([None, "simple", "other"])
    elif fn == "ionize":
        req["n"] = rng.choice([0, 1, 2, 3, 4, rng.randint(-3, 40)])
    elif fn == "slater":
        req["n"] = rng.choice([1, 2, 3, 4, 5, 6, 7, rng.randint(-1, 9)])
        req["o"] = rng.choice(["s", "p", "d", "f", "s", "p", "d", "f", "g", "x", ""])
        req["alle"] = rng.random() < 0.4
    return req


def py(req):
    ec = ElectronicConfiguration(req["conf"])
    fn = req["fn"]
    if fn == "conf":
        return [[k[0], k[1], v] for k, v in ec.conf.items()]
    if fn == "to_str":
        return ec.to_str()
    if fn == "ne":
        return ec.ne()
    if fn == "max_n":
        return ec.max_n()
    if fn == "max_l":
        return ec.max_l(req["n"])
    if fn == "electrons_per_shell":
        return [[s, v] for s, v in ec.electrons_per_shell().items()]
    if fn == "shell2int":
        return [list(t) for t in ec.shell2int()]
    if fn == "last_subshell":
        (n, o), e = ec.last_subshell(req["wrt"])
        return [[n, o], e]
    if fn == "nvalence":
        return ec.nvalence(req["block"], req["period"], req["method"])
    if fn == "spin_occupations":
        return [[k[0], k[1], d["pairs"], d["alpha"], d["beta"], d["unpaired"]]
                for k, d in ec.spin_occupations().items()]
    if fn == "unpaired":
        return ec.unpaired_electrons()
    if fn == "magmom":
        return fbits(ec.spin_only_magnetic_moment())
    if fn == "ionize":
        return ec.ionize(req["n"]).to_str()
    if fn == "sort":
        return [[k[0], k[1], v] for k, v in ec.sort(inplace=False).items()]
    if fn == "largest_core":
        r = ec.get_largest_core()
        return None if r is None else [r[0], r[1].to_str()]
    if fn == "get_valence":
        return ec.get_valence().to_str()
    if fn == "slater":
        return fbits(ec.slater_screening(req["n"], req["o"], req["alle"]))
    raise KeyError(fn)


if __name__ == "__main__":
    main("econf_diff", gen, py, n=20_000)
