from mendeleev.econf import ElectronicConfiguration

ec = ElectronicConfiguration("1s1")
print(ec.get_largest_core())  # None
print(ec.get_valence())  # expected 1s1; actually TypeError: cannot unpack non-iterable NoneType
