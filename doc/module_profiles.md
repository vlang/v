# Experimental module policies

Put `@[verify: 'silver']` immediately before the module declaration. Run `v verify`
on the module directory in CI. A skipped function in a selected silver module makes
verification incomplete (exit 3), even with `--allow-skips`. A disproved obligation
still fails verification. Ordinary compilation does not run an SMT solver.

Use `@[profile: 'ravenscar']` before the module declaration to restrict worker boundaries.
Pass scalar copies, channels or explicitly shared arguments to direct worker functions.
The checker rejects mutable globals and ordinary mutable array arguments to workers.
This experimental subset does not analyze foreign code, transitive pointer sharing through
channels or the behavior of imported modules. It cannot certify race freedom.
