from mendeleev.ion import Ion
try:
    print(Ion("Cl", 1).ionic_potential())  # no ionic radius is recorded for Cl+
except Exception as e:
    print(type(e).__name__, e)  # StatisticsError: mean requires at least one data point
