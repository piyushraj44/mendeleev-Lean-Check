import mendeleev

hf = mendeleev.element("Hf")
print(hf.econf)
print("zeff(4d) =", hf.zeff(n=4, o="d"))  # 18.85; Slater (1930) gives 72 - 39.15 = 32.85
print("zeff(5d) =", hf.zeff(n=5, o="d"))  # no 5f electrons, so this one is fine
