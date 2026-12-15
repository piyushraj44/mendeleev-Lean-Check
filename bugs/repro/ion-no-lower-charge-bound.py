from mendeleev.ion import Ion
ion = Ion("Cl", -50)  # accepted: only q == 0 and q > Z are rejected
print(ion.q, ion.electrons)  # -50 67 (a chlorine atom holding 67 electrons)
