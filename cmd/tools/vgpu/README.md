# vgpu

Experimental standalone V compiler for Apple Silicon with Metal, inspired by
[gpucc](https://github.com/kklemon/gpucc). It accepts a small subset of V.
The standalone compiler can rebuild itself. The full `cmd/v` compiler is still outside
this subset. Its entry files use types such as `[]string` that vgpu cannot yet compile.

Build the driver with Clang for the Objective-C Metal bridge. Run these commands from the
repository root on an arm64 Mac with the command line tools installed.

```sh
./vnew -cc clang -o /tmp/vgpu cmd/tools/vgpu
/tmp/vgpu -o /tmp/hello.o examples/hello_world.v
/tmp/vgpu -o /tmp/hello examples/hello_world.v
/tmp/hello
./vnew -cc clang cmd/tools/vgpu/main_test.v
```

The input can be a single script, a file with `fn main()`, or a directory containing one
`main` module. The bootstrap tool uses V's filename filters for directory inputs. An output name
ending in `.o` requests the raw arm64 Mach-O object. Other names request a linked executable.

## GPU self-builds

From the repository root on an arm64 Mac, run

```sh
./vnew self -b gpu -o /tmp/v_gpu x2
/tmp/v_gpu self -o /tmp/v_gpu_next
/tmp/v_gpu_next -o /tmp/hello examples/hello_world.v
/tmp/hello
```

The first command uses the regular V compiler to bootstrap the host tool and Clang to build
the native support object for Metal, file I/O and linking. Metal compiles
`standalone/driver.c.v` and its diagnostics module to an arm64 Mach-O object.
The linker combines these two objects, embedding a copy of the native support object
and the device sources for reuse.
The `x2` option runs the newly linked compiler for the second build.

Each subsequent `self` uses the V driver and Metal kernels from the working tree.
The system linker links the fresh GPU-generated driver object with the embedded native
support and packages the same kernels for compiling programs outside the repository.
A failed compilation or link leaves the previous standalone executable intact.
These generations need the SDK and linker but can run without the bootstrap V compiler.
Repeat the initial bootstrap after changes to `metal.m` or `standalone/runtime.m`.

With no `-o`, both self commands write `v_gpu` in the repository root and leave `v` alone.
Use `/tmp/v_gpu self -o /tmp/driver.o` to inspect the GPU-generated driver without linking.
The standalone input directory reader supports ordinary V files and skips tests, Windows,
JS and WASM files. Use explicit input files when other build selectors are needed.

## Supported subset

- Functions with up to eight named `int` parameters and a single `int` result or no result.
  Forward calls and recursion work. Integer functions need a top-level return.
- Decimal integers from `-2147483648` through `2147483647`, parentheses, unary minus,
  arithmetic, local variables, assignment, `+=`, `-=`, `++` and `--`.
- Each condition requires a single comparison. Parentheses can group the entire comparison
  or either operand. Comparisons cannot serve as integer operands or function arguments.
- `if` with an optional `else`, integer-valued `if` expressions in returns and assignments,
  and condition-controlled `for` loops.
- `println` with a signed integer expression or a plain string literal without escapes
  or interpolation.
- Simple imports such as `import lib.maths` with calls to public functions like
  `maths.product()`. The host looks under the program directory, then `vlib` (relative to
  the working directory for the standalone compiler). Imported files must declare the
  module named by the final path component. Use plain dotted paths without aliases.
- Explicit `fn C.name(...)` declarations with up to eight `int` or `&char` parameters and an
  optional `int` return. An `&char` argument must be a plain C string literal such as `c'abc'`.
  The object contains external branch relocations. The caller must declare the correct ABI.

Global declarations, collections, structs, methods, generics, compile-time constructs
and the V runtime are outside this subset. Use valid V code. Syntax and type
checks are incomplete and the tool does not provide runtime safety checks. Limits include
4 MiB of padded input, 4096 functions, 64 locals per function including parameters, 32 nested
statement blocks and 64 pending expression operators. Device compilation errors stop the build.
There is no fallback to the standard compiler.

## Execution

The V driver reads files and passes the bytes and offsets to Metal. The Objective-C bridge
compiles the compute kernels at runtime and submits five ordered dispatches.

1. One worker per file tokenizes its own byte range.
2. A single worker resolves imports and indexes signatures and body spans. On a missing
   module it requests the path by source span. The host appends the files and resubmits.
3. One worker per function parses statements, resolves locals and calls, and emits arm64
   instructions. The expression parser uses an explicit operator stack.
4. A single worker computes text and relocation offsets and writes Mach-O metadata.
5. One worker per function resolves calls and writes native instructions and relocations
   directly into the object. The host receives the final object or a diagnostic.

The host writes the object and invokes Apple's `ld` with libSystem when linking is requested.
No host compiler processes the input program. The device algorithms in `frontend.h`,
`arm64.h` and `macho.h` use a shared pointer and buffer layout. Metal address spaces and
entry points live in the two `.metal` files. A future CUDA implementation needs its own
dispatch bridge, address space definitions and kernels calling the same device routines.
The target architecture and object format are independent of the compute API.
