# Suspension contracts

`@[nosuspend]` checks a V function and every function body reachable through
its direct calls. The compiler reports suspension points with the root
function, call chain, and source location. Checks run during ordinary
compilation and `-check`, including instantiated generic functions.
Suspension points in startup code or unrelated functions do not violate
the contract.

```v
@[nosuspend]
fn update_state(n int) int {
	return n + 1
}
```

Checks cover `spawn`, channel send and receive (`<-`, `chan <-`), `select`,
`lock`/`rlock`, and known blocking calls such as `time.sleep`,
`sync.Mutex.lock`, `sync.RwMutex.lock`, `sync.WaitGroup.wait`,
`sync.Barrier.wait`, `sync.Semaphore.wait`, `sync.Cond.wait`, and blocking
OS or network IO reached through `C`.
Array literals such as `[a, b]`, indexing and slicing of arrays, `.len`, and
iteration over arrays and maps are allowed. Builtin operations that a build
lowers to runtime helpers are rejected conservatively even when they do not
block, because those helpers reach indirect calls or unannotated C
allocation and output: map indexing, assignment, and membership (`m[k]`,
`m[k] = v`, `k in m`), map literals with entries, array append (`a << x`),
`[]T{...}` array initialization, string concatenation and comparison,
interpolation of more than one part, and other lowered builtins. A custom
`str` method and a folded literal `+` are accepted. An annotation on a V
callee does not hide its body: the compiler still checks it. Cached imports
are read from source when their bodies are needed for suspension checks.
Recursion is checked without revisiting the same body.

This check is conservative. Operations whose suspension behavior cannot be
proved are rejected, even when a particular execution would not block. This
includes indirect function calls, interface dispatch, bound method values,
unexpanded compile-time code, and calls without an analyzable function body
or `C` contract. The standalone FastC backend rejects V suspension
contracts; use the C backend. Contracts on function aliases and interface
declarations are unsupported and produce an error. Annotate V or C function
declarations instead.

## Foreign functions and termination

C declarations are assumed to suspend unless explicitly annotated with
`@[nosuspend]`. The annotation is a trusted foreign contract, so the
declaration author must verify it. `@[nosuspend]` on a C declaration still
asserts non-blocking for declarations not marked `@[blocking]`; combining both
on one declaration reports the `@[blocking]` marker. Standard non-blocking memory copying,
comparison, searching, freeing, and string-length primitives carry these
contracts, and so do the C math functions that `math` calls, such as
`math.sqrt`, `math.sin`, `math.exp`, `math.log` and `math.pow`.

Calls to the known `panic`, `exit`, `C.exit`, and `C.abort` functions are
exempt, including their arguments handling for termination, because they
terminate execution. Statements before a terminating call remain checked.
The exemption applies only to the actual `builtin`, `os`, and `C`
declarations: local bindings or struct fields that spell the same name are
still rejected as indirect calls.

## The `@[blocking]` marker

`@[blocking]` marks a V function or C declaration as a blocking operation. It
extends the compiler's hardcoded blocking-call list with a trusted marker, so a
`@[nosuspend]` function that reaches it is rejected even when the callee's body
would not otherwise be recognized as blocking. Because the marker is trusted,
the declaration author must verify that the operation may suspend. A
`@[blocking]` declaration that no `@[nosuspend]` function reaches compiles
normally.

```v
@[blocking]
fn query_slow() int {
	return 1
}

fn main() {
	assert query_slow() == 1
}
```

Calling `query_slow()` from a `@[nosuspend]` function is rejected with a
suspension diagnostic.
