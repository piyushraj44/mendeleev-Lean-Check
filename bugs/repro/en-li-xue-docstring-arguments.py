import inspect
from mendeleev.electronegativity import li_xue

print("signature:", list(inspect.signature(li_xue).parameters))
print([l.strip() for l in li_xue.__doc__.splitlines() if "Args" in l or ":" in l][:6])
