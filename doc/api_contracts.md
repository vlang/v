# API contracts

This page defines the contract policy for public V APIs. It builds on
[safety.md](safety.md) (memory and type safety) and [nosuspend.md](nosuspend.md)
(the `@[nosuspend]` compiler check). A contract is the promise a function makes
to its callers about safety and suspension; callers should be able to read that
promise from the declaration, its documentation, and its name.

## Principles

1. **Safe by default.** Ordinary V code must not require `unsafe`. Operations
   that can violate memory safety are marked `@[unsafe]`; their doc comments
   state the preconditions callers must uphold. Provide a safe wrapper whenever
   the preconditions can be checked or the operation can be expressed safely.
2. **Blocking is part of the contract.** Any public function that may wait on
   scheduling, locks, channels, IO, or another thread must say so. Document
   unbounded waits explicitly. Mark functions that are provably non-blocking
   with `@[nosuspend]`, which the compiler checks (see `nosuspend.md`).
3. **Offer a bounded escape hatch.** Where the underlying primitive supports a
   timeout or non-blocking attempt, expose a bounded sibling named with a
   `try_` prefix, a `timed_` prefix, or a `_timeout` suffix. The unbounded
   entry point stays for callers that accept an unbounded wait.
4. **One implementation.** Blocking and non-blocking entry points must share a
   single implementation of the underlying state machine. Do not duplicate the
   protocol, locking discipline, or resource cleanup in a second copy; only the
   wait policy (block, try, or timed wait) may differ.
5. **Unsafe is inherent, not a failure.** C interop, the runtime and GC, and
   atomic or low-level synchronization need `unsafe`. The goal is to contain
   and document those capabilities, not to eliminate them.

## Contract annotations

| Annotation or name | Meaning |
| --- | --- |
| `@[unsafe]` | Caller must satisfy documented preconditions; calls require an `unsafe` block |
| `@[nosuspend]` | Compiler-checked promise that the function and its callees cannot suspend |
| `try_*` | Non-blocking attempt; returns immediately when the operation cannot complete |
| `timed_*`, `*_timeout` | Bounded wait with an explicit duration or deadline |
| plain name | May block indefinitely unless documented or annotated otherwise |

An `@[unsafe]` function can also be blocking, and a `@[nosuspend]` function can
be safe without being `@[unsafe]`. The annotations answer different questions:
`@[unsafe]` asks "what must the caller guarantee?", while `@[nosuspend]` asks
"can this call suspend?". Do not use one as a substitute for the other.

```v
struct Counter {
mut:
	value int
}

// new_counter creates a zeroed Counter.
fn new_counter() Counter {
	return Counter{}
}

// increment adds one to the counter without suspending.
@[nosuspend]
fn (mut c Counter) increment() {
	c.value++
}

// try_decrement decrements the counter if its value is positive.
// It never suspends and reports false when no decrement was possible.
@[nosuspend]
fn (mut c Counter) try_decrement() bool {
	if c.value == 0 {
		return false
	}
	c.value--
	return true
}

fn main() {
	mut c := new_counter()
	c.increment()
	assert c.try_decrement()
}
```

## Documenting the wait

A public function that waits must name the primitive it waits on and state
whether the wait is bounded. For example, a lock wrapper that calls
`Mutex.lock` should say "blocks until the mutex is acquired", and should point
readers to its `try_lock` sibling. Documentation that only describes the return
value is not enough when a call can block forever.

Calls to `@[nosuspend]` C declarations remain trusted foreign contracts: the
declaration author is responsible for verifying them, as described in
`nosuspend.md`.

## Auditing

`cmd/tools/vcontract_audit.v` is a read-only AST audit tool for public
functions in `vlib/`. It classifies each public function by its `@[unsafe]` and
`@[nosuspend]` annotations, the blocking constructs reachable in its body
(`spawn`, channel send/receive, `select`, `lock`/`rlock`, `time.sleep`, and
known blocking sync, OS, or C calls), and whether a matching bounded sibling
exists. Run it with `--json`, `--markdown`, or `--check` (which exits non-zero
on policy violations for the given path).

```sh
./v run cmd/tools/vcontract_audit.v --check vlib/sync
```

The audit is a syntactic aid, not a proof. It does not type-check, follow
indirect calls, or replace the compiler's `@[nosuspend]` check. A clean report
means no statically visible unbounded blocking contract was found; a human
review is still required for foreign calls and public API design.
