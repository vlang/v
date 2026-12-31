# Linux AMD64 backend

Build and run a Linux x86-64 executable with `./v -b amd64 run program.v`.
Add `-prod` before `run` to enable the shared native SSA optimizer, including for large
programs such as `cmd/v`. AMD64 uses linear scan to reuse callee-saved registers as values
become dead. Use `-show-regalloc-stats` to see how many values received registers.
The backend is experimental and currently uses no garbage collector.
Debug builds include native backtrace helpers.
The AMD64 backend rejects `lock` and `rlock` blocks because it cannot synchronize shared values.
Use the C backend for programs that require these blocks.

On Linux AMD64, you can test two generations without replacing your current compiler.

```sh
./v -b native self -o v-stage1
./v-stage1 -b native self -o v-stage2
./v-stage2 -b native run examples/hello_world.v
```

Linux AMD64 uses the `sync` runtime for buffered channels and emits native atomic operations.
AMD64 self-builds still use serial transform and reachability analysis. Recursive passes can
exceed an 8 MiB stack. On Linux, `v self` with the AMD64 backend raises the child compiler's
soft stack limit to 64 MiB when needed, up to the hard limit. It preserves a larger stack.
Native failures are reported directly without retrying through the C bootstrap.

Optimizing the full compiler can exceed the default compiler memory limit. On a Linux AMD64
host with enough RAM, you can raise the limit for this build alone. For example,

```sh
./v -memory-limit 32G -prod -b amd64 -show-regalloc-stats -o v-amd64 cmd/v
./v-amd64 version
```

For macOS and Windows x86-64 the backend writes relocatable objects only (Mach-O and PE/COFF):
`./v -b amd64 -os macos -o program.o program.v`. Link the object with the target toolchain.
Without an explicit `-o file.o` output, these targets are rejected.

Single-file programs that only print string literals use the shared native SSA reduced runtime.
Debug, profiling, and object builds retain the ordinary runtime.

When appending a string with `+= match`, the final matching arm contributes its value
even without an explicit `else`. An unmatched input appends an empty string.

A callback without a return value can infer `T` as `void` for a parameter of type `fn () T`.
The inferred call uses the same specialization as an explicit `[void]` call.

Concrete generic sum types retain their variant tags and payload layouts, including recursive
pointer variants such as `Tree[T] = Empty | &Node[T]`. The binary search tree regression exercises
insertion, deletion, recursive methods, and floating-point values in normal, production, and
serial compilation modes:

```sh
./v vlib/v/gen/amd64/native_generic_sum_test.v
```

Custom errors returned as pointers preserve their concrete type and message when stored in
`IError`, including inside a Result. Test both native compilation modes with:

```sh
./v -b amd64 vlib/v/tests/result_custom_error_pointer_test.v
./v -prod -b amd64 vlib/v/tests/result_custom_error_pointer_test.v
```

See the native backend section in [the language documentation](../../../../doc/docs.md) for
platform and C interoperability restrictions.
