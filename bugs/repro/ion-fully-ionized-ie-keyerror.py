from mendeleev.ion import Ion
try:
    print(Ion("H", 1).ie)
except KeyError as e:
    print("KeyError", e)  # H+ has no next ionization energy: ionenergies[2] is missing
