from mendeleev.ion import Ion
ion = Ion("Cl", -1)
for attr in ("ie", "ea"):
    try:
        print(attr, getattr(ion, attr))
    except KeyError as e:
        print(attr, "KeyError", e)  # ie looks up ionenergies[0], ea looks up ionenergies[-1]
