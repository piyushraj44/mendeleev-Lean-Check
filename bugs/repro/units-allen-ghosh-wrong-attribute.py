"""The unit of Allen's and Ghosh's electronegativity is registered on the method, not on the stored value."""
from mendeleev import element

fe = element("Fe")
print("en_allen =", fe.en_allen)
for name in ("en_allen_u", "en_ghosh_u", "electronegativity_allen_u"):
    try:
        print(name, getattr(fe, name))
    except Exception as e:
        print(name, "->", type(e).__name__, e)
