# Contracts

> `SKILL.md` says when to prove. This reference covers the syntax of a contract
> and what each kind of build does with it.

A contract is part of a function's signature: `requires` clauses are
preconditions and `ensures` clauses are postconditions. Conditions are ordinary
V Boolean expressions over the parameters and, in postconditions, `result`.

## Declaring one

```v
fn maximum(a u32, b u32) u32
	ensures
		result >= a
		result >= b
		result == a || result == b
{
	if a >= b {
		return a
	}
	return b
}

fn main() {
	assert maximum(3, 5) == 5
}
```

`result` is immutable and specification-only. It names the actual returned
value; it is not a variable the body can read or assign. A postcondition applies
to every normal return, early ones included, and the return expression is
evaluated once.

Put each condition on its own line, or separate them with commas. Both clause
sections appear after the return type and before the body. Outside a contract,
`requires`, `ensures` and `result` are ordinary names - which is why a contracted
function may not have parameters with those names.

The third clause above is what makes the contract a maximum: "at least as large
as both" would also accept always returning the largest `u32`.

## What a precondition buys

```v
fn successor(x u32) u32
	requires
		x < 100
	ensures
		result == x + 1
{
	return x + 1
}

fn successor_twice(x u32) u32
	requires
		x < 99
	ensures
		result == x + 2
{
	return successor(successor(x))
}

fn main() {
	assert successor_twice(41) == 43
}
```

When proving a body, the verifier assumes its preconditions. Every call must
prove the callee's preconditions for the arguments it is given, and afterwards
the callee's postconditions describe the returned value - the caller does not
need the callee's body. That is why `successor_twice` can be proved from
`successor`'s contract alone.

A caller that uses a contract stays unproved while the callee has an unproved
goal. A failed goal in a callee without a contract does not block its callers:
their own goals can be reported as proved, while the run still exits 1. Read a
proved goal together with the exit code.

A function's guarantee is conditional on its preconditions. Each function with
`requires` also gets a satisfiability query: `requires false` or contradictory
clauses fail, and body proofs are blocked when satisfiability is disproved or
unknown.

## What is supported

Runtime contracts support ordinary functions with immutable value parameters
and value or void returns, including arrays, strings, structs and numeric types.
A void function has no `result` binding. Conditions may read parameters and, in
postconditions, `result`. Builtin field access, lengths, indexing, slicing,
comparisons, membership and scalar operators are supported.

The checker rejects overloaded operators and custom indexing, including implicit
calls inside aggregate equality. Ordinary function calls, interpolation, globals,
compile-time execution and mutation are unsupported until an effect analysis can
check them. Generics, unnamed multiple returns, default parameters,
pointers and option/result signatures are unsupported. `@[inline]` is accepted; other
attributes on contracted functions are rejected.

For multiple returns, name the slots and refer to them in `ensures`. When an `if` or
`match` returns a pair, the verifier checks the postcondition in each arm.

```v
fn ordered(a u32, b u32) (lo u32, hi u32)
	ensures
		lo <= hi
		(lo == a && hi == b) || (lo == b && hi == a)
{
	return if a > b { b, a } else { a, b }
}

fn lookup(key string) (value int, found bool)
	ensures
		found == (key == 'one')
		found == (value == 1)
{
	return match key {
		'one' { 1, true }
		else { 0, false }
	}
}

fn main() {
	lo, hi := ordered(4, 2)
	assert lo == 2 && hi == 4
	value, found := lookup('one')
	assert found && value == 1
}
```

The static verifier's subset is narrower than the runtime language. See
[SUBSET.md](SUBSET.md) before promising that a contract can be proved.

## Runtime behavior

In ordinary builds, preconditions run at entry and postconditions run on
normal return. A failed condition is an assertion failure at the contract's
source location. Postconditions run after user `defer` blocks, and not while
unwinding a panic or when no normal return value exists.

`-prod` builds still validate the expressions and types, then erase the checks.
A condition therefore cannot do work the function needs: no macros, no proof
mode, no mathematical integer types. Runtime contracts currently require the
standard C backend; other backends reject them explicitly.

The runtime body may use ordinary V beyond the verifier's subset. Compiling a
contract never establishes a proof - run `v verify` for that.

## Shared contracts

Use an earlier `spec fn` to name a Boolean predicate in a contract. A method
can inherit clauses from a `spec interface` when its receiver explicitly
implements the interface. Declare them in order in the same file.

```v
spec fn small(x u32) bool {
	return x < 100
}

spec interface Stepper {
	step(x u32) u32 {
		requires
			small(x)
		ensures
			result == x + 1
	}
}

struct Counter implements Stepper {}

fn (c Counter) step(value u32) u32 {
	return value + 1
}

fn main() {
	c := Counter{}
	assert c.step(41) == 42
}
```

## Rejected forms

A mutable method returning a value cannot declare a direct postcondition.

```v ignore
struct Counter {
mut:
	value int
}

fn (mut c Counter) bump() int
	ensures
		result == c.value + 1
{
	c.value++
	return c.value
}

fn main() {}
```

The same rule covers generics, unnamed multiple returns and pointer parameters. Move the
contract to a free function with value parameters if a proof matters more than
the receiver.

## Explicit measures and write restrictions

A void method can combine `requires c.value < 10`, `modifies c.value` and
`ensures c.value == old(c.value) + 1`. The runtime checks the precondition before
the method body. The verifier assumes it at entry and checks it at direct calls.

Use `decreases n` to select the integer parameter for a recursive proof.
In an `ensures` clause, `old(x)` can refer to an immutable input.
For a simple mutable method, `modifies self.len` allows a direct write to
`self.len` and rejects a direct write to another field such as `self.cap`.
Local reassignments need no frame entry. Indexed writes and appends to other mutable
parameters are rejected.
A void method can follow the frame with `ensures self.len >= old(self.len)` to check
the final scalar field against its entry value. Direct callers can use that bound
after the call. Without an `ensures` clause the written field has an unknown value.
Integer and Boolean fields outside the frame keep their values.
