# mendeleev Lean Check

[mendeleev](https://github.com/lmmentel/mendeleev), the Python library of element, ion and isotope data, mirrored in Lean 4 and raced against the real library.

Work in progress. Pinned to mendeleev commit `b30426e`.

## Run

```bash
python -m venv .venv && .venv/bin/pip install -r requirements.txt
cd lean && lake build && lake build utils_diff econf_diff en_diff ion_diff element_diff && cd ..
.venv/bin/python difftest/utils_diff.py
```
