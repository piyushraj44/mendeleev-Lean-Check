"""Isotopes without natural abundance reported as stable."""
from mendeleev import element

for z, a in ((3, 12), (43, 83), (43, 84), (43, 85), (102, 248)):
    iso = element(z).isotope(a)
    print(iso.atomic_number, iso.mass_number, "abundance:", iso.abundance, "is_stable:", iso.is_stable)
print("Tc stable isotopes:", [i.mass_number for i in element("Tc").isotopes if i.is_stable])
