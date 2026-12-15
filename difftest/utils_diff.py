"Race MendeleevLean.Utils against mendeleev.utils."
from harness import main
from mendeleev.utils import coeffs


def gen(rng):
    pick = lambda: rng.choice([0, 1, 2, -1, -2, rng.randint(-12, 12), rng.randint(-10**6, 10**6)])
    return {"fn": "coeffs", "a": pick(), "b": rng.choice([2, pick()])}


def py(req):
    return list(coeffs(req["a"], req["b"]))


if __name__ == "__main__":
    main("utils_diff", gen, py)
