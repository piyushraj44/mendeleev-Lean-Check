# Fixes

Fixes for four of the bugs, each with a mendeleev test that fails on `b30426e` and passes after. Lean proves each fixed version matches the spec, and the patched mendeleev was raced against the Lean model of the fix with 0 disagreements on 3 seeds. mendeleev's own suite has no new failures.

| Patch | Test | Lean proof |
| --- | --- | --- |
| [en-stored-scales-not-callable](en-stored-scales-not-callable.patch) | `test_stored_scales_are_callable` | `fixed_three_scales_ok` |
| [econf-slater-nf-screens-nd](econf-slater-nf-screens-nd.patch) | `test_slater_screening_right_group_does_not_screen` | `fixed_eq_spec` (every configuration), `fixed_matches_spec_all_real` |
| [inchi-prefix-typo](inchi-prefix-typo.patch) | `test_inchi_prefix` | `fixed_inchi_prefix_all` |
| [ion-anion-name](ion-anion-name.patch) | `test_ion_name_sign` | `fixed_name_spec` |

To race a fix, install mendeleev with the patch applied and run `difftest/fix_simple_diff.py` or `difftest/fix_slater_diff.py`.
