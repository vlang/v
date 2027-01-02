---
name: v-verify
description: Check V contracts and arithmetic with v verify, Z3 or cvc5 and interpret results.
license: MIT
---

# Proving V code

`v verify` is V's static prover. It turns contracts, assertions and the
arithmetic in a function into SMT queries and asks a solver whether every one
holds. Runtime checks and the prover are separate: a build checks contracts on
the inputs it sees, and `v verify` proves them for every input the preconditions
allow. A contract that compiles is not a contract that is proved.

## Resource Routing

- `references/CONTRACTS.md` - Read when writing `requires`/`ensures`, when a
  contract is rejected, or when deciding what a runtime build does with it.
- `references/SUBSET.md` - Read when the verifier skips a function, when an
  arithmetic obligation fails, or before saying a function is verified.
- `references/SOLVERS.md` - Read when choosing Z3 or cvc5, tuning limits, or
  interpreting exit codes, counterexamples and the cache.

## Quick Reference

| You want | Command |
| --- | --- |
| Get JSON for one function and its dependencies | `v verify --agent --only down .` |
| Find changed proof queries | `v verify --agent --baseline previous.json .` |
| Reuse exact checks after editing | `v verify --agent --incremental .proofs .` |
| Save a failing scalar assertion as a test | `v verify --emit-tests cases_test.v checks.v` |
| Check effects | `v verify --require no_alloc,no_write,no_io checks.v` |
| Check worker joins | `v verify --require isolated workers.v` |
| Check emitted unsigned arithmetic | `v verify --check-c-backend mix.v` |
| Write a checked proof repair | `v verify --agent --repair fixed.v current.v` |
| Preview a contract | `v verify --agent --only successor --infer-contracts current.v` |
| Check contract compatibility | Add `--preserve-contracts` to the version comparison below |
| Compare versions | `v verify --agent --only pick --against old.v current.v` |
| Compare scalar functions | `v verify --only optimized --equivalent reference .` |
| Build after verification | `v verify --build ./app .` |
| Prove one file | `v verify file.v` |
| Prove module range subtypes | `v verify .` |
| Prove a module directory | `v verify path/to/module` |
| Accept partial coverage | `v verify --allow-skips file.v` |
| Use cvc5 | `v verify --solver-kind cvc5 --solver cvc5 file.v` |
| Raise the proof budget | `v verify --resource-limit 2000000 file.v` |
| Inspect the queries | `v verify --emit-smt out.smt2 file.v` |

## The shape of a contract

```v
fn successor(x u32) u32
	requires
		x < 100
	ensures
		result == x + 1
{
	return x + 1
}

fn main() {
	assert successor(41) == 42
}
```

The clauses sit after the return type and before the body. `requires` states
what the caller must supply; `ensures` states what the function promises.
`result` is available only in `ensures`: it names the returned value without
creating a variable in the body. Each condition is an ordinary V Boolean
expression, and a postcondition applies to every normal return.

## Read the answer, not just the exit code

| Exit code | Meaning |
| --- | --- |
| 0 | Every generated obligation was proved |
| 1 | At least one obligation was disproved or left unknown |
| 2 | Invalid input, type error, or a solver/tool error |
| 3 | Incomplete coverage, or nothing was checked |

Exit 0 is a claim about the obligations that were generated, not a functional
specification: a supported function with no contracts, assertions or risky
arithmetic may generate none. The summary line and the skip list are part of the
answer, so read them before saying a file is verified.

Use `@[never_panics]` to make reachable explicit panics fail verification.
A `@[total]` function can use `assert i >= 0, 'decreases'` in a countdown loop.

## Working through a failed proof

1. Run `v verify --agent --only NAME .`. Check `only` and `functions_checked`
   to confirm the scope. Save the JSON as `previous.json`.
2. Read `goals`. For a failing case, inspect `obligation.path_condition` and
   the values in `counterexample`. Try the inputs in a regression test before editing.
   For an open hole, review `suggestion`. Apply the assertion and verify again.
3. Run the same command with `--baseline previous.json`. Inspect `changed_queries`
   to see which proof tasks changed. Recheck the failing case even when that list is empty.
4. Remove the focus and verify the whole selection before reporting module coverage.
   Use `--build` with a fresh output path if you need an executable.

For repairs and contract previews, inspect `edits_verified` separately from `exit_code`.
The original input may still fail. Review proposed preconditions before adopting them.
For a file in `vlib`, both commands check the edited copy and leave the input unchanged.

If the verifier cannot prove `assert i == 1` after `for i > 1 { i-- }`, `--repair`
can insert `assert i >= 1, 'invariant'` at the start of the loop in the verified copy.

## Choosing proof obligations

A test checks the inputs it names. A contract covers every input its precondition allows.
Check the solver status for each obligation. An unknown result leaves the question open.

## Related Skills

- **Writing tests**: see [v-testing](../v-testing/SKILL.md) for the evidence a
  proof does not replace.
- **The build loop**: see [v-workflow](../v-workflow/SKILL.md) for where
  `v verify` fits after `v -check` and the tests.
- **The language rules**: see [v-lang](../v-lang/SKILL.md) for what the checker
  accepts in a contract expression.
- **Through the MCP server**: see [v-mcp](../v-mcp/SKILL.md) for the
  `v_verify` tool.
