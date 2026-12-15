from mendeleev import element

for z in (1, 9):
    s = element(z).electronegativity_sanderson()
    print(z, type(s).__name__, getattr(s, "shape", None), s)
