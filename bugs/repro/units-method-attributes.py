"""Units registered for methods: hardness_u, softness_u and nine electronegativity_*_u raise TypeError."""
from mendeleev import element

fe = element("Fe")
for name in ("hardness_u", "softness_u", "electronegativity_allen_u", "electronegativity_allred_rochow_u",
             "electronegativity_mulliken_u", "electronegativity_nagle_u"):
    try:
        print(name, getattr(fe, name))
    except Exception as e:
        print(name, "->", type(e).__name__, e)
