---
name: v-memory
description: V memory, GC modes, allocator contexts, ownership, unsafe code and C interop.
license: MIT
---

# Memory in V

The default needs no thought: the Boehm collector traces and frees what is no
longer reachable. Every question below only arises when you leave that default.

## Resource Routing

- `references/OWNERSHIP.md` - Read when `-ownership` is in play, or when you want
  a use-after-move caught at compile time rather than at 3am.
- `references/UNSAFE.md` - Read before writing any `unsafe` block, and before
  passing a V pointer into C.

## Quick Reference

| Situation | Mode |
| --- | --- |
| An ordinary program | default (Boehm GC) — do nothing |
| A short-lived batch job, or a self-contained binary | `-gc none` |
| A compiler or batch tool | `-prealloc` |
| You want use-after-move caught at compile time | `-ownership` |
| Talking to a C library | `unsafe`, and keep it in one place |
| Tuning, before guessing | measure peak memory and time per mode |

**Default**: leave the GC alone. `-gc none` and `-prealloc` are not performance
switches; they remove the collector and move the responsibility to you.

## The modes

```bash
v run main.v                    # Boehm tracing GC
v -gc none -prod main.v         # no collector at all
v -gc vgc -prod main.v          # V's own mark-and-sweep collector
v -prealloc -prod main.v        # arena allocation
```

| Mode | Frees | Cost |
| --- | --- | --- |
| Boehm (default) | unreachable memory | tracing pauses; memory is not returned promptly |
| `-gc none` | nothing, unless you do | you must free; no cycles; no finalisers |
| `-gc vgc` | unreachable memory | V's mark-and-sweep; `-d vgc_parallel_mark` marks in parallel |
| `-prealloc` | everything, at exit | only good for one-shot single-threaded work |

`-gc none` means no cycle collection, so a reference cycle leaks. For a program
that runs once and exits — a compiler, a code generator, a batch script — that
trade is usually worth it.

`-prealloc` is documented as suitable only for short-lived, single-threaded,
batch-like programs. Do not reach for it in a server.

**Race builds are the exception to all of it.** `-race` uses the C allocator
and no collector, like `-gc none`: ThreadSanitizer has to see every allocation and
free, which Boehm and an arena hide. So `-race` rejects every other `-gc` mode,
including `-gc boehm` and `-gc vgc`, and `-prealloc`, and a race build of a
program that relies on the GC will leak; that is fine for a test run. It also
needs `clang` or `gcc` with the ThreadSanitizer runtime, and prefers `clang`,
because gcc does not instrument copies of whole struct values such as strings and
arrays, so it misses races on them.

**Cross-compiled executables are another exception.** They run without a
collector, except for Linux amd64 executables built on macOS, for which V
compiles its bundled Boehm. For every other target, an explicit `-gc boehm` is
rejected, and the default prints a warning. Build natively for the target to
keep the GC.

## Declaring a memory model in `v.mod`

Set `memory` in `v.mod` to state whether a project needs a collector. Valid
values are `'gc'`, `'none'`, `'nogc'`, `'freestanding'` and `''` (unspecified,
the default). Unknown values are parse errors.

```v
import v.vmod

fn main() {
	manifest := vmod.decode("Module { name: 'app' memory: 'none' }")!
	assert manifest.memory == 'none'
}
```

`v memory [--strict-memory] [dir]` prints the declared model for the root and
its local dependencies (`unspecified` when missing). In strict mode, a root that
declares `'none'`, `'nogc'` or `'freestanding'` requires every dependency to
explicitly declare one of those three models. `'gc'` and `unspecified`
dependencies fail. A root declaring `'gc'` or leaving `memory` unspecified
accepts all models.

## Require an allocator at function boundaries

Use `@[allocator]` for an allocating function and choose an `arena.Allocator` at its entry
point. Direct calls inside another annotated function forward its allocator implicitly.
Build with `-explicit-alloc` to check application functions that lack a context, including
buffer growth and allocations inside callees. Keep argument construction inside the context
as well. Arguments are evaluated before the called function selects its allocator.

```v compile
import arena

@[allocator]
fn values(n int) []int {
	return []int{len: n, init: index}
}

@[allocator]
fn work() {
	assert values(3) == [0, 1, 2]
}

fn main() {
	work(arena.heap_allocator())
}
```

An annotated function requires an allocator even without the strict flag.

```v failcompile
import arena

@[allocator]
fn work() {
	_ = [1, 2, 3]
}

fn main() {
	work()
}
```

See `doc/allocator-contexts.md` for scope restoration, arena lifetimes, function values,
and supported modes. `allocator_context_test.v` here checks the strict flag's accepted and
rejected forms.

## Check before you optimise

Measure the peak memory and the time of the real workload under each mode, for
example with `/usr/bin/time -l` on macOS or `/usr/bin/time -v` on Linux. Under the
GC, `gc_heap_usage()` and `gc_memory_use()` report the collector's view from inside
the program. `-gc none` on a program that allocates heavily and exits quickly can
be a large win; on a long-running one it is a leak generator. Measure first.

## Ownership: catching a move at compile time

V has an optional ownership system, off by default, enabled with `-ownership`. It
tracks owned values and rejects using one after it has been moved:

```v ignore
fn main() {
	s1 := 'hello'.to_owned()
	s2 := s1          // s1 is moved into s2
	println(s1)       // error: use of moved value: `s1`
}
```

Strings created with `.to_owned()` or `.clone()`, ordinary string slices, and the
`Owned` / `Copy` / `Drop` / `MustConsume` struct markers participate. Literals and primitives are
unaffected; arbitrary structs, maps and slices are not tracked as owned on their
own. `doc/ownership.md` is the reference; `references/OWNERSHIP.md` here is the summary.

```bash
v -ownership file.v        # check and compile
```

It also defines a `ownership` compile-time flag, so `$if ownership ? { ... }` and
`*_d_ownership.v` files select the enabled behaviour.

## unsafe

`unsafe` exists for C interop and for a handful of low-level primitives. It is not
a way to make the compiler stop complaining.

The rule: one `unsafe` block, as small as possible, with a comment saying why it is
sound. If a function needs two, split it so each has one.

```v ignore
// sum adds `n` ints starting at `p`. The C caller guarantees that `p` points to
// at least `n` of them, which the type cannot express.
fn sum(p &int, n int) int {
	mut total := 0
	for i in 0 .. n {
		total += unsafe { p[i] }
	}
	return total
}

fn main() {
	values := [1, 2, 3]
	assert sum(values.data, values.len) == 6
}
```

`unsafe` is a block in the language, not a module: there is nothing to import.

`-checked-unsafe` puts the checks back for a hardening build: index bounds are
still checked inside `unsafe` and `@[direct_array_access]`, and with `-gc none` V
allocations are tracked, so a double free or a use-after-free panics instead of
corrupting memory. It is for tests, fuzzing and hardening builds:

```v compile
fn main() {
	values := [1, 2, 3]
	index := 5
	// `v -checked-unsafe -gc none run main.v` panics here instead of reading
	// past `values`.
	_ := unsafe { values[index] }
}
```

See `references/UNSAFE.md` for what it does not check and what that costs.

## C interop

V's own rule is the one to follow: avoid `C.` and `JS.` in plain `.v` files and put
the interop in `.c.v` or `.js.v` files. Then the compiler can tell which code is
platform-specific, and `-Wimpure-v` catches an interop call that escaped.

```v ignore
// buffer_windows.c.v
module main

fn windows_only() int {
	unsafe {
		return C.GetLastError()
	}
}
```

A V pointer handed to C must not be freed or moved by the caller, and the C side
must not retain it after the V object goes out of scope. See `references/UNSAFE.md`.

## Validation

```bash
v -ownership file.v            # catch a move at compile time
/usr/bin/time -l ./main        # macOS; `-v` on Linux: measure before changing the mode
v -check main.v                # plain, portable V
```

For library code add `-shared`. See [v-workflow](../v-workflow/SKILL.md).

## Related Skills

- **The language rules**: see [v-lang](../v-lang/SKILL.md) for `mut` and for when
  to reach for a struct rather than a map, which changes how much is allocated.
- **The build loop**: see [v-workflow](../v-workflow/SKILL.md) for `-prod` and
  the other flags this skill uses.
- **Concurrency**: see [v-concurrency](../v-concurrency/SKILL.md) for the shared
  state whose lifetime a lock has to protect.
