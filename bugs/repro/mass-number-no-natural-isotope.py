"""mass_number for elements without a natural isotope is just the first row of the table."""
from mendeleev import element

for sym in ("Tc", "Pu", "Og"):
    e = element(sym)
    print(sym, "mass_number:", e.mass_number, "neutrons:", e.neutrons,
          "| first isotope in table:", e.isotopes[0].mass_number)
