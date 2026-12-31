# Solvers, limits and results

> `SKILL.md` covers the command. This reference covers the solver, the budget
> and how to read what came back.

## Installing a solver

Ordinary proofs need an external SMT solver. Install [Z3](https://github.com/Z3Prover/z3)
(the default) or [cvc5](https://cvc5.github.io/). Ordinary V compilation does not
need one. Bitwise certificate replay also runs without a solver.

The solver is looked up in this order: `--solver`, then `Z3_EXE` (or `CVC5_EXE`
for cvc5), then `z3` (or `cvc5`) on `PATH`. Solvers run as separate processes
over SMT-LIB input with literal arguments, never through a shell.

## The command

```sh
v verify properties.v
v verify path/to/module
v verify --solver /path/to/z3 --resource-limit 1000000 properties.v
v verify --solver-kind cvc5 --solver /path/to/cvc5 properties.v
v verify --cache-dir .vproof-cache path/to/module
v verify --jobs 4 path/to/module
v verify --allow-skips properties.v
```

| Flag | Meaning |
| --- | --- |
| `--solver-kind KIND` | `z3` (default) or `cvc5` |
| `--solver PATH` | The solver executable |
| `--resource-limit N` | Deterministic work budget per query, 1 to 4294967295 |
| `--timeout-ms N` | Emergency wall-clock watchdog, 1 to 3600000 |
| `--jobs N` | Solver processes to run at once; 0 uses VJOBS or every CPU (max 1024) |
| `--cache-dir DIR` | Trusted local cache of exact proved queries |
| `--allow-skips` | Permit exit 0 on a checked subset; the skip list stays visible |
| `--check-c-backend` | In module main, compare a file's only `u32` or `u64` function with its C |
| `--emit-smt FILE` | Save the independent queries, with expected-answer comments |

Paths select the host-compatible C-backend sources: a directory contributes its
sources, and explicit files must also match the host selection. Test files and
excluded platform or define suffixes are rejected, so the compiler cannot omit a
proved source from the check. `VFLAGS` is cleared.

`--emit-smt` refuses to overwrite an existing file. Emitting a query is not a
proof: replaying it with `z3 file.smt2` (or `cvc5 --lang=smt2 file.smt2`) checks
one query, and modular queries assume their callees' contracts.

## The two budgets

`--resource-limit` is the primary budget: solver work units per query, passed to
Z3 as `:rlimit` and to cvc5 as `--rlimit-per`. Units are specific to a solver
build and cannot be compared across backends or versions. Resource exhaustion is
inconclusive, never success.

`--timeout-ms` is a separate watchdog for a stuck process, not a deterministic
proof budget. It can interrupt a severely delayed run. Counterexample retrieval
is a separate invocation with the same limits, and a failed retrieval never turns
a disproof into success. Combined solver output is capped at one MiB. The solver
process also gets a time limit ten seconds above the watchdog, so it stops by
itself when the verifier was killed.
`--jobs` changes how many solver processes run at once, not a query's work
budget; on an overloaded machine it can still make the `--timeout-ms` watchdog
fire.

## Exit codes and results

| Code | Meaning |
| --- | --- |
| 0 | Every generated obligation was proved |
| 1 | At least one obligation was disproved, unknown, or blocked by a failed callee |
| 2 | Invalid input, malformed syntax, type error, or solver/tool error |
| 3 | Incomplete coverage, or no functions checked, without a proof/tool failure |

Partial coverage exits 3 by default; `--allow-skips` makes a successful subset
exit 0, but an entirely skipped selection never succeeds.

A proof obligation requires the solver to answer exactly `unsat`; `sat` means a
counterexample exists. The precondition satisfiability query is the reverse: it
requires `sat`, and `unsat` reports impossible requirements. Unknown answers and
watchdog interruptions are inconclusive. Malformed output, nonzero exits and
solver diagnostics are errors.

Failure diagnostics name the source location, the function and the condition,
and give concrete parameter values when the solver supplies a model. For a
modular call, a counterexample may use a value the callee's contract permits
even if its current body never returns it: strengthen an underspecified contract
rather than blaming the caller's body.

## The cache

`--cache-dir DIR` opts into a trusted local cache of successful exact `unsat`
answers. The key covers the query bytes, schema, solver backend, executable
content and version, limits, working directory and effective environment.
Feasibility, counterexample, unknown and error results are never cached, and
corrupt or mismatched entries are misses.

Unix cache entries and directories must belong to the current user and not be
writable by others; symlink entries are ignored. On Windows the directory ACLs
are the user's responsibility. Anyone who can alter the cache is trusted, just
like the solver installation: the records are memoized answers, not
independently checkable certificates.

With `--incremental DIR`, successful feasibility checks can also be reused.
Look for `reused_functions` and `rechecked_functions` in the agent report.

## Finite certificates

For a small scalar assertion such as `assert x != 0` under `requires x > 0` with a
`u8` parameter, try `v verify --emit-certificate checks.proof checks.v`.
Replay with `v verify --check-certificate checks.proof checks.v` without a solver.

## Bitwise equivalence certificates

For two bitwise functions such as `optimized` and `reference` in `masks.v`, use
`v verify --only optimized --equivalent reference --emit-certificate mask.proof masks.v`.
Use a fresh output path. Replace `--emit-certificate` with `--check-certificate`
to replay without a solver. Changing even a newline in the source invalidates the table.
With `--agent`, look for `certificate_checked` after replay.

## Through the MCP server

Pass `agent` and `only` to `v_verify` for a focused proof report.
The tool takes `path` plus optional `solver_kind`, `resource_limit`,
`timeout_ms` and `allow_skips`, and returns the exit code, a `result` label
(`proved`, `unproved`, `invalid` or `incomplete`), the parsed counts and the
verifier output. It never writes the project; `cache_dir` and `emit_smt` are not
exposed because they write files.
