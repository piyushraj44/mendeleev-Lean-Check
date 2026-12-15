"""The InChI string starts with 'InchI=1S/' instead of 'InChI=1S/'."""
from mendeleev import element

fe = element("Fe")
print(fe.inchi)               # InchI=1S/Fe   (should be InChI=1S/Fe)
print(fe.nist_webbook_url)
print(fe.inchi.startswith("InChI=1S/"))
