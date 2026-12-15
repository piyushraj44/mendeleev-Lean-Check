from mendeleev.models import with_uncertainty
try:
    print(with_uncertainty(1234.0, 12.0))  # digits = -1 -> format spec '.-1f'
except ValueError as e:
    print("ValueError", e)
