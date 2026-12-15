from mendeleev.electronegativity import allred_rochow, cottrell_sutton, gordy

for fn in (cottrell_sutton, gordy):
    print(fn.__name__, "docstring says:", " ".join(fn.__doc__.split()[:14]))
zeff, r = 5.2, 64.0  # fluorine
print("allred_rochow  :", allred_rochow(zeff, r))
print("cottrell_sutton:", cottrell_sutton(zeff, r))
print("gordy          :", gordy(zeff, r))
