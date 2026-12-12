---
name: v-verify
description: Proving V contracts, assertions and arithmetic safety with `v verify` and an SMT solver (Z3 or cvc5). Use when writing `requires`/`ensures` contracts, when a proof fails or a function is skipped, when choosing solver limits, or when a property should be proved instead of only tested. Does not cover writing tests (see v-testing), the build loop (see v-workflow), the language rules (see v-lang), or the command surface (see v-tools).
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
| Prove one file | `v verify file.v` |
| Prove a module directory | `v verify path/to/module` |
| Accept partial coverage | `v verify --allow-skips file.v` |
| Use cvc5 | `v verify --solver-kind cvc5 --solver cvc5 file.v` |
| Raise the proof budget | `v verify --resource-limit 2000000 file.v` |
| Inspect the queries | `v verify --emit-smt out.smt2 file.v` |

## The shape of a contract

```v ignore
fn successor(x u32) u32
	requires
		x < 100
	ensures
		result == x + 1
{
	return x + 1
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

## Prove what a test cannot

A test checks the inputs it names. A contract quantifies over every input the
precondition allows, and the verifier either proves it or returns a concrete
counterexample. Reach for it when the boundary is the point (an index, an
overflow, a postcondition), and keep ordinary tests for behavior.

## Related Skills

- **Writing tests**: see [v-testing](../v-testing/SKILL.md) for the evidence a
  proof does not replace.
- **The build loop**: see [v-workflow](../v-workflow/SKILL.md) for where
  `v verify` fits after `v -check` and the tests.
- **The language rules**: see [v-lang](../v-lang/SKILL.md) for what the checker
  accepts in a contract expression.
- **Through the MCP server**: see [v-mcp](../v-mcp/SKILL.md) for the
  `v_verify` tool.
