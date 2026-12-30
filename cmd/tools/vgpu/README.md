# vgpu

Experimental standalone V compiler for Apple Silicon with Metal, inspired by
[gpucc](https://github.com/kklemon/gpucc). It accepts a small subset of V.
It cannot build the V compiler yet. The first unsupported construct in `cmd/v` is an import.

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
`main` module. The driver uses V's filename filters for directory inputs. An output name
ending in `.o` requests the raw arm64 Mach-O object. Other names request a linked executable.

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

Imports, global declarations, collections, structs, methods, generics, compile-time constructs,
native interop and the V runtime are outside this subset. Use valid V code. Syntax and type
checks are incomplete and the tool does not provide runtime safety checks. Limits include
4 MiB of padded input, 4096 functions, 64 locals per function including parameters, 32 nested
statement blocks and 64 pending expression operators. Device compilation errors stop the build.
There is no fallback to the standard compiler.

## Execution

The V driver reads files and passes the bytes and offsets to Metal. The Objective-C bridge
compiles the compute kernels at runtime and submits five ordered dispatches.

1. One worker per file tokenizes its own byte range.
2. A single worker indexes signatures and body spans.
3. One worker per function parses statements, resolves locals and calls, and emits arm64
   instructions. The expression parser uses an explicit operator stack.
4. A single worker computes text and relocation offsets and writes Mach-O metadata.
5. One worker per function resolves calls and writes native instructions and relocations
   directly into the object. Only the final object or an error goes back to V.

The host writes the object and invokes Apple's `ld` with libSystem when linking is requested.
No host compiler processes the input program. The device algorithms in `frontend.h`,
`arm64.h` and `macho.h` use a shared pointer and buffer layout. Metal address spaces and
entry points live in the two `.metal` files. A future CUDA implementation needs its own
dispatch bridge, address space definitions and kernels calling the same device routines.
The target architecture and object format are independent of the compute API.
