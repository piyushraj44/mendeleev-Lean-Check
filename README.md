# mendeleev Lean Check

[mendeleev](https://github.com/lmmentel/mendeleev), the Python library of element, ion and isotope data, copied into Lean 4 and raced against the real library. It found 22 bugs, 19 of them not reported before. See [bugs/FINDINGS.md](bugs/FINDINGS.md).

Pinned to mendeleev commit `b30426e`. Lean 4.37.0, no Mathlib.

## How it works

1. **Copy the Python into Lean.** `lean/MendeleevLean/<Area>/Model.lean` follows the Python line by line, with the file and line it copies.
2. **Race them.** `difftest/<area>_diff.py` sends the same random inputs to the Lean model and to the real mendeleev, and compares the answers (floats bit for bit). Every area agrees on every input for 3 random seeds. If they disagree, the model gets fixed, never the Python side.
3. **Say what it should do.** `Spec.lean` has the textbook version (Slater 1930, Parr 1999, and so on). `Props.lean` has theorems that Lean checks: some prove the code is right, others prove it differs from the spec with a concrete example.
4. **Check it on the real library.** Every difference that the real mendeleev also shows becomes a bug record with a script that reproduces it.

It also has fixes for four of the bugs, with Lean proofs that each fix is correct. See [fixes/](fixes/README.md).

Areas: electronic configurations, electronegativity, ions and formatting, elements, isotopes and units.

## Run

```bash
python -m venv .venv && .venv/bin/pip install -r requirements.txt
cd lean && lake build && lake build utils_diff econf_diff en_diff ion_diff element_diff && cd ..
.venv/bin/python difftest/econf_diff.py
```

I used Claude Opus 5.5 and Sonnet 5.5 to write the Lean models and test scripts, and checked the findings and reran every reproducer myself.

## Licence

The code, models, tests and bug records in this repository are under the MIT licence in [LICENSE](LICENSE). mendeleev is a separate project under its own MIT licence, and `requirements.txt` installs it rather than copying it here. `lean/MendeleevLean/Element/Data.lean` is exported from mendeleev's database by `difftest/export_element_data.py`. The Python excerpts quoted in the model comments come from mendeleev.
