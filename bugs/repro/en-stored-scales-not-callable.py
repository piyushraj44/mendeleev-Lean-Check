"""electronegativity() on a scale that is a stored float crashes for every element."""
from mendeleev import element

fe = element("Fe")
print("advertised:", fe.electronegativity_scales())
for scale in ("miedema", "gunnarsson-lundqvist", "robles-bartolotti"):
    try:
        print(scale, fe.electronegativity(scale))
    except Exception as e:
        print(scale, "->", type(e).__name__, e)   # TypeError: 'float' object is not callable
