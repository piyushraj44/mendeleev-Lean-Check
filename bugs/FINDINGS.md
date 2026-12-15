# Findings

mendeleev at commit `b30426e`. 22 bugs, 19 not in the issue tracker.

Each one has a record in `bugs/<id>.yaml`, a script in `bugs/repro/<id>.py` that shows it on the real library, and a Lean theorem named in the record.

## Most serious

- **Three electronegativity scales always crash.** `element("Si").electronegativity("miedema")` gives `TypeError: 'float' object is not callable`. Same for `gunnarsson-lundqvist` and `robles-bartolotti`, on every element.
- **Slater's rules are wrong for 4d and 5d.** nf electrons are counted as screening nd. `element("Hf").zeff(4, "d")` gives 18.85; Slater gives 32.85. 89 element/subshell pairs are affected.
- **84 isotopes that don't occur in nature are marked stable**, including Tc-83, Tc-84 and Tc-85. Technetium has no stable isotopes.
- **`mass_number` is wrong for elements with no stable isotope.** It falls back to the first row of the table: Tc gives 83, Pu gives 221.

## All

| Bug | Area | Kind | Upstream |
| --- | --- | --- | --- |
| [en-stored-scales-not-callable](en-stored-scales-not-callable.yaml) | Element | crash | new |
| [econf-slater-nf-screens-nd](econf-slater-nf-screens-nd.yaml) | Econf | wrong result | new |
| [isotope-unbound-marked-stable](isotope-unbound-marked-stable.yaml) | Isotope | data | new |
| [mass-number-no-natural-isotope](mass-number-no-natural-isotope.yaml) | Element | wrong result | new |
| [inchi-prefix-typo](inchi-prefix-typo.yaml) | Element | wrong result | new |
| [ion-anion-name](ion-anion-name.yaml) | Ion | wrong result | new |
| [ion-no-lower-charge-bound](ion-no-lower-charge-bound.yaml) | Ion | wrong result | new |
| [ion-anion-ie-keyerror](ion-anion-ie-keyerror.yaml) | Ion | crash | new |
| [ion-fully-ionized-ie-keyerror](ion-fully-ionized-ie-keyerror.yaml) | Ion | crash | new |
| [ion-ionic-potential-no-radii](ion-ionic-potential-no-radii.yaml) | Ion | crash | new |
| [units-method-attributes](units-method-attributes.yaml) | Units | crash | new |
| [units-wrong-registered-unit](units-wrong-registered-unit.yaml) | Units | wrong unit | new |
| [units-phase-transition-on-element](units-phase-transition-on-element.yaml) | Units | crash | new |
| [units-allen-ghosh-wrong-attribute](units-allen-ghosh-wrong-attribute.yaml) | Units | wrong unit | new |
| [with-uncertainty-large-uncertainty](with-uncertainty-large-uncertainty.yaml) | Formatting | crash | new |
| [with-uncertainty-none-value](with-uncertainty-none-value.yaml) | Formatting | crash | new |
| [en-electrophilicity-docstring](en-electrophilicity-docstring.yaml) | Electronegativity | docs | new |
| [en-docstrings-say-allred-rochow](en-docstrings-say-allred-rochow.yaml) | Electronegativity | docs | new |
| [en-li-xue-docstring-arguments](en-li-xue-docstring-arguments.yaml) | Electronegativity | docs | new |
| [en-sanderson-array](en-sanderson-array.yaml) | Electronegativity | wrong result | #290, PR #291 |
| [econf-shell2int-index-error](econf-shell2int-index-error.yaml) | Econf | crash | PR #294 |
| [econf-get-valence-hydrogen](econf-get-valence-hydrogen.yaml) | Econf | crash | PR #295 |

The stored data I spot-checked (ionization energies, electron affinities, Pauling values, covalent radii, atomic weights, Clementi constants) matched NIST, CIAAW and the original papers.
