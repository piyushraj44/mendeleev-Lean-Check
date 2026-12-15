from mendeleev.models import with_uncertainty
try:
    print(with_uncertainty(None, 0.1))
except TypeError as e:
    print("TypeError", e)  # only (None, None) is handled; a missing value with a known uncertainty crashes
