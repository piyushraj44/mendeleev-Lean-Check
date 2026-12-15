"""Units for critical_temperature etc. are registered for Element, but the attribute is on PhaseTransition."""
from mendeleev import element

fe = element("Fe")
for name in ("critical_temperature_u", "critical_pressure_u", "triple_point_temperature_u", "triple_point_pressure_u"):
    try:
        print(name, getattr(fe, name))
    except Exception as e:
        print(name, "->", type(e).__name__, e)
print("on the phase transition:", fe.phase_transitions[0].critical_temperature_u)
