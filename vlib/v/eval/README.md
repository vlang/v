# Eval backend

The eval backend executes the checked flat AST directly:

```sh
./v -b eval run program.v argument
```

When building a compiler with a limited set of backends, include eval with
`./v -compile-backend eval self`.

## References

Runtime evaluation preserves the identity of addressed local variables, globals, and struct
fields. Assigning through a pointer updates the original storage, and later assignments to the
variable are visible through its pointers. Locals returned by reference retain their storage.
Pointer fields default to nil, so recursive structures do not recursively initialize their
pointees. Nil pointers are distinct from absent options.

Pointer receivers and mutable arguments share addressed storage. A pointer to a struct or an
array can be used to update its fields or elements. Pointer equality compares storage identity.
Typed pointers can round-trip through `voidptr` without losing their original pointee type.

Dynamic arrays and maps retain shared allocation identities. Element references survive a local
container going out of scope or being rebound. Growing an array beyond its capacity allocates a
new buffer while existing references retain the old one. Map entry references retain their
storage when other entries are inserted or removed. Explicit
`clone()` creates independent container storage, and fixed arrays retain value semantics.
Array arguments and arrays returned by methods preserve their shared buffers during both runtime
and compile-time evaluation. Cloning nested dynamic arrays recursively clones their array layers;
dynamic array and map fields inside copied structs retain their shared storage.

A slice used directly in a variable declaration or array field initializer gets independent
storage outside `unsafe` when either its source or its destination is mutable. This implicit
clone copies nested dynamic-array layers, just like explicit `clone()`. Slices inside `unsafe`,
immutable slices of immutable arrays, direct slice arguments, and returned views retain their
shared storage. Runtime evaluation, parser-only embedding, and compile-time evaluation follow
these same rules.

Reserved capacity is tracked separately from materialized elements. Large AST reservations do
not initialize every spare slot; pointer reads and writes materialize only the slots they touch.
Runtime `map.reserve` validates its `u32` capacity hint while retaining lazy entry allocation
and shared map storage.

Embedding callers should use `runner.array_values(array)` and `map.entries_snapshot()` to read
current container contents. The public `values` and `entries` fields hold construction data or
header snapshots; aliases may have changed the underlying storage since those headers were made.

## Native memory and runtime operations

The runtime evaluator models allocation, deallocation, memory copying, string buffers, typed
pointer indexing, and pointer offsets in its own memory store. `string.str`, array `data`, raw
array headers, and compatible typed-pointer casts can access that store. Integer pointer
round trips use addresses registered by the evaluator; arbitrary host addresses are rejected.
Reads and writes check allocation bounds, nil pointers, and freed allocations.
Ordinary strings expose protected copied buffers. Strings borrowed from evaluator-owned mutable
allocations retain writable views of those allocations, including their literal ownership flags.
Cached string pointers retain their source buffers so host garbage collection cannot reuse their
identity for another string.
Byte views of managed structs and array storage retain the original allocation and support
bounded byte offsets. One-past pointers can be formed, but cannot be dereferenced.

The supported atomic load, store, exchange, fetch, and compare-exchange operations act on this
storage with the width named by the operation. Evaluation is serial; these operations do not
introduce concurrent execution.
The native leading-zero, trailing-zero, and population-count intrinsics used by `math.bits`
preserve their 32-bit and 64-bit operand widths.

Runtime adapters provide string operations, clocks and stopwatches, CPU and memory queries,
peak-memory reporting, filesystem operations, files, and child processes. POSIX directory streams
retain native entry ordering and types while exposing bounded evaluator-owned entries.
The adapters preserve result/option wrappers and
mutable receiver state. Other native C calls produce an unsupported-operation error rather than
calling an arbitrary host address. Files, directory streams, and child processes owned by a run
are closed when that run ends or the evaluator resets.

String-to-float conversion and `strconv.atof64` use V's numeric parser in both evaluation modes.
They preserve parsing options, result errors, subnormal values, signed zero, and `f32` rounding.

Mutexes, reader/writer locks, and semaphores retain their state in serial execution. Try operations
report whether a lock or token is available. An operation that would wait for another thread
reports an error; concurrent execution is not implemented.

## Generics

Runtime calls bind explicit and inferred generic arguments. Bindings carry through nested calls,
generic struct fields and defaults, receiver methods, and closures. The evaluator uses declared
argument types where available, including integer widths and imported type aliases.
Floating-point casts preserve `f32` rounding and unsigned integer conversions. Successful implicit
returns from result-returning functions, including closures, produce successful results.
Iteration variables retain their element types. Rune literals decode Unicode code points, and
inferred fixed arrays retain their dimensions. Type queries use declared types without evaluating
expressions whose types are known.
Conditional and unsafe-block expressions retain their inferred result types, including local
branch declarations. `if` follows the compiler's first-primitive-branch rule, while numeric `match`
results use the compiler's common storage type. Type inference does not execute conditions or
initializers, and result conversion happens before an enclosing expression consumes the value.

Scalar printing and interpolation preserve rune characters and signed or unsigned integer widths.
Formatted interpolation supports bounded static widths and precisions for integer bases, string
padding, and floating-point output. Unsupported format combinations report an explicit error.

## Program arguments

The CLI forwards arguments after `run program.v` to the interpreted program's `os.args`. Its
first entry identifies the source input. Flags after the input belong to the interpreted program.

Embedding callers can provide their own arguments before execution:

```v
import v.eval

fn main() {
	mut runner := eval.create()
	runner.set_script_args(['example.v', 'input.v'])
	runner.run_text('import os\nfn main() { println(os.args[1]) }') or { panic(err) }
	assert runner.stdout() == 'input.v\n'
}
```

`set_script_args` copies its input and retains it across runs. Each run starts with a fresh copy
of that configuration, available during global initialization as well as `main`. Supplying an
empty array explicitly gives the program an empty `os.args`.

An interpreted `exit(code)` stops the current run without terminating an embedding application.
Read `runner.exit_code()` afterward; the CLI forwards that status to its caller. Each new run
resets the exit code to zero. `runner.exit_status()` also reports whether `exit` was called, which
distinguishes `exit(0)` from a normal return, and `runner.panic_status()` reports whether the run
stopped in `panic` or a failed `assert`, with its message.

`run_checked` runs a parsed program with an `ExecutionContext` and classifies the result:

```v
import v.eval
import v.parser
import v.pref

fn main() {
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	a := p.parse_text('main.v', 'import os\nfn main() { println(os.args[1])\n exit(3) }')
	mut runner := eval.new(prefs)
	outcome := runner.run_checked(a, eval.ExecutionContext{
		args:           ['main.v', 'input.v']
		capture_output: true
	})
	assert outcome.kind == .exited
	assert outcome.exit_code == 3
	assert runner.stdout() == 'input.v\n'
}
```

The context's arguments become `os.args`; an empty list stays empty. The outcome kind is `.ok`,
`.exited`, `.panic_` (with the panic message), or `.runtime_error` (with the error message).
Afterwards the evaluator's previous output capture and script arguments are restored.

## Runtime control flow

Array, map, and string loops observe changes to live container variables during iteration.
Mutable loop values refer directly to their elements, so appending to a container does not discard
those changes. Calls and slices used as loop sources are evaluated once. Range bounds follow the
compiler's capture rules: stable variable and field expressions remain live, while calls and
compound expressions are captured before the loop. Map loops containing a deletion use a value
snapshot with the same inline-copy rules as native execution.

Runtime `goto` resolves labels in active statement lists, including jumps out of nested blocks
and loops. It preserves local storage when a backward jump repeats a declaration, and follows
native scoped and function-defer ordering. A jump cannot cross a function boundary; entering an
inactive child scope is explicitly unsupported. Compile-time evaluation rejects `goto`.

## Self-hosting status

Managed references, runtime generic bindings, native memory, and operating-system adapters are
prerequisites for interpreting the V compiler. A complete self-host check also has to exercise
the compiler's parser, checker, code generator, and external C compiler together.

A host compiler for large interpreted graphs can be built with Boehm collection:

```sh
./v -b c -no-parallel -cc tcc -no-prealloc -gc boehm -compile-backend eval self
```

Both `-no-prealloc` and the explicit collector selection are required for this compiler build.
The host collector reclaims evaluator objects during long runs.

This command exercises the compiler through eval with its arena allocator, caches, and background
memory monitor disabled. The serial evaluator cannot run the monitor concurrently with compilation:

```sh
ulimit -S -s 65536
GC_FREE_SPACE_DIVISOR=8 ./v -no-parallel -no-prealloc -gc none -b eval run vlib/v/v.v \
  --no-cache -no-memory-limit -silent -no-parallel -no-prealloc -gc none \
  -o /tmp/v-eval-self.c vlib/v/v.v
```

The POSIX stack setting gives the TCC host 64 MiB for nested evaluator calls; the Boehm setting
requests more frequent host collection during the probe.

A successful self-host check must produce compiler output and then build and run the resulting
compiler. The focused evaluator tests cover the language features above; they do not establish
that end-to-end result.

Compile-time evaluation continues to reject pointer operations and host operations.
Pointer type and layout queries remain available there.
