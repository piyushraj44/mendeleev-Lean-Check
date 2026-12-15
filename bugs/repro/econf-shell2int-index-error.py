from mendeleev.econf import ElectronicConfiguration

ec = ElectronicConfiguration("[Ar] 3d6 4s2")
print(ec.shell2int())  # expected [(1, 0, 2), ...]; actually IndexError
