from mendeleev import element

f = element("F")
mu = -f.electronegativity_mulliken()       # chemical potential, -chi
eta = f.hardness()                         # library definition: (I - A) / 2
print("electrophilicity()      :", f.electrophilicity())
print("mu^2 / (2 eta) (hardness):", mu**2 / (2 * eta))
