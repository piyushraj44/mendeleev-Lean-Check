"""miedema_molar_volume is a molar volume, but its unit is cm^3 (not cm^3/mol)."""
from mendeleev import element
from mendeleev.models import UNIT_CACHE

fe = element("Fe")
print(fe.miedema_molar_volume_u)                       # 7.09 cm^3, should be cm^3/mol
print("atomic_volume_u (same kind of quantity):", fe.atomic_volume_u)
print("allred_rochow unit:", UNIT_CACHE[("Element", "electronegativity_allred_rochow")], "(formula Zeff/r^2 gives e/pm^2)")
