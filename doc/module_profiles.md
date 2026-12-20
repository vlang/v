# Module policies

Put `@[verify: 'silver']` immediately before the module declaration. Run `v verify`
on the module directory in CI. A skipped function in a selected silver module makes
verification incomplete (exit 3), even with `--allow-skips`. A disproved obligation
still fails verification. Ordinary compilation does not run an SMT solver.

Use `@[profile: 'ravenscar']` before the module declaration to restrict worker boundaries.
Pass scalar copies, channels or explicitly shared arguments to direct worker functions.
The checker rejects mutable globals and ordinary mutable array arguments to workers.
Worker channels must carry scalars such as integers, booleans or enum members.
A channel of arrays or pointers could share writable storage with the sender.
The profile does not analyze foreign code or the behavior of imported modules.
It cannot certify race freedom for an entire application.

## Verification levels

The solver checks every generated obligation
at every level. Without `--allow-skips`, any skipped function still fails verification.
With that option, the level sets a minimum for each selected module with skipped functions.

| Level | Required coverage |
| --- | --- |
| `stone` | At least one checked function in the module |
| `bronze` | Stone plus all public functions |
| `silver` | All selected functions |
| `gold` | Silver plus postconditions on public value-returning functions |
| `platinum` | Silver plus postconditions on all value-returning functions |

Use one level consistently across files in a module. A postcondition can be weak or
trivial. The level does not measure the quality of its specification.
