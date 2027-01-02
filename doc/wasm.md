# WebAssembly backend

V's WebAssembly backend lowers the checked and transformed program to `v.ssa`, then emits a
WebAssembly binary directly. It shares SSA construction and optimization with the ARM64 backend.
`-prod` runs the SSA optimizer, including scalar local promotion and phi elimination, before
WebAssembly generation. No C compiler, Emscripten, or Binaryen is needed to emit the module.

The standard compiler builds only the C backend by default. A WebAssembly request automatically
builds and runs a cached full compiler; subsequent requests reuse it while its sources are current.
Compile a program with:

```sh
./v self
./v -b wasm -o hello.wasm examples/hello_world.v
./v -prod -b wasm -o hello.wasm examples/hello_world.v
```

Run the output with V's own WebAssembly interpreter, without an external Wasm engine:

```sh
./v run hello.wasm
./v -b wasm run examples/hello_world.v
./v run examples/wasm_codegen/add.v > add.wasm
./v wasm --invoke add add.wasm 20 22
```

`v file.wasm` also runs the binary. The default entry point is `_start`; use `--invoke` for a
named export. The [`wasm.runtime` module](../vlib/wasm/runtime/README.md) provides the same runtime
to V applications, including typed host callbacks, memory access, and configurable execution
limits. Its WASI host supplies stdio, arguments, an empty environment, and process exit.

A standalone compiler built from `vlib/v/v.v` needs `-compile-backend wasm` or `-all-backends`
when it is compiled. `-d skip_wasm` excludes WebAssembly from a compiler build.

## Embedding the same module in different hosts

`-b wasm` emits standard WebAssembly usable by browsers, Node.js, Wasmer, and other runtimes.
There is no separate `-b wasmer` backend: Wasmer loads the same binary. WASI is a set of host
imports, not a different binary format. Pure computation needs no imports; printing needs
`wasi_snapshot_preview1.fd_write`, and process exit needs `wasi_snapshot_preview1.proc_exit`.
A browser must supply any requested imports, including WASI functions if the program uses them.
The accepted `-os browser` and `-os wasi` aliases select the same wasm32 ABI; they do not supply
host services or remove imports.

The [add example](../examples/wasm/add.v) has no `main` and no host dependencies:

```v
module main

pub fn add(a int, b int) int {
	return a + b
}
```

Compile once and call the same export from Node.js and Wasmer (both print `42`):

```sh
./v -b wasm -o add.wasm examples/wasm/add.v
node examples/wasm/add.mjs add.wasm
wasmer run add.wasm --invoke add 20 22
```

In a browser, serve the module with the `application/wasm` MIME type:

```js
const { instance } = await WebAssembly.instantiateStreaming(fetch('add.wasm'), {});
console.log(instance.exports.add(20, 22)); // 42
```

Rust hosts can use Wasmer's `wasmer` crate:

```rust
use wasmer::{imports, Instance, Module, Store, TypedFunction};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut store = Store::default();
    let module = Module::from_file(&store, "add.wasm")?;
    let instance = Instance::new(&mut store, &module, &imports! {})?;
    let add: TypedFunction<(i32, i32), i32> =
        instance.exports.get_typed_function(&store, "add")?;
    assert_eq!(add.call(&mut store, 20, 22)?, 42);
    Ok(())
}
```

C hosts can load the binary using Wasmer's standard WebAssembly C API (`wasm.h`): create a
store and module, instantiate with an empty import vector, find the `add` export by name, then
use `wasm_func_call` with two `WASM_I32` arguments and one `WASM_I32` result. It is a WebAssembly
export, not a native symbol for `dlopen` or a native C function pointer. See the
[Wasmer embedding documentation](https://docs.wasmer.io/runtime/) for host API setup.

Use scalar signatures for a portable host API:

| V type | WebAssembly type | JavaScript value |
| --- | --- | --- |
| `int`, `u32`, small integers, `bool` | `i32` | `Number` (`bool`: 0 or 1) |
| `i64`, `u64` | `i64` | `BigInt` |
| `f32` | `f32` | `Number` |
| `f64` | `f64` | `Number` |
| pointers, `isize`, `usize` | `i32` | byte offset in exported `memory` |

Unsigned results retain their bits: use `value >>> 0` for a `u32` or pointer result, and
`BigInt.asUintN(64, value)` for `u64`. Aggregate layouts are experimental and should not be
used as a stable host ABI. `@[export: 'name']` gives a function a stable external name.

### Canonical-ABI strings

`-d wasm_cabi` gives exported functions the string signatures of the WebAssembly component
model's canonical ABI, so tools such as `wasm-tools component new` can lift them:

```sh
./v -d wasm_cabi -b wasm -o greet.wasm greet.v
```

Each `string` parameter becomes two `i32` parameters, the offset and the length of the UTF-8
bytes. A `string` result becomes one `i32`, the offset of an 8-byte (offset, length) pair. The
next call to an export with strings overwrites that pair, so read it first. Scalar parameters
and results keep the types in the table above. Without the define, a string is an internal
pointer.

The module also exports `cabi_realloc(old, old_size, align, new_size) -> i32`, which hosts use to
allocate string arguments; the name is then reserved. Resizing a block, or passing a `new_size` of
0, returns the old block to the allocator. Blocks above 4096 bytes are not reused. The guest does
not free its string arguments, because V code may keep them.

Other aggregates (structs, arrays, options, results, multiple return values) and signatures with
more than 16 flattened parameters are not supported. Such an export keeps its internal signature,
and the compiler prints a warning if the function has an `@[export]` attribute.

### Components

`-component -wit <file.wit>` writes a WebAssembly component instead of a core module, without
other tools. Hosts call a component with typed values, and do not handle memory themselves:

```sh
./v -b wasm -component -wit examples/wasm/component/greeter.wit -o greeter.wasm \
	examples/wasm/component/greeter.v
```

The component exports exactly the functions that the world of the WIT file exports, with the names
and types of the WIT. The WIT export `add-one` is the V function that is exported as `add_one`.
`-component` implies `-d wasm_cabi`, so V functions can have `string` parameters and results. If a
function is missing or its signature does not match the WIT, the compiler reports an error and
writes no file. `init` functions and `main` run when a host instantiates the component. See
[the example](../examples/wasm/component/README.md) for a host that calls a component.

Limits:

- The WIT file needs exactly one world. That world can only export functions, and their parameters
  and results can only have primitive types, `string`, and aliases of these.
- Imports of the core module are not in the WIT. Guests that print, exit or have a `main` can get
  component imports like `imp0-wasi-snapshot-preview1-fd-write`, which standard component runtimes
  do not provide. These imports only pass numbers, so a host cannot read the printed text either.
- `run`, `crun`, `test`, `-shared` and `-o -` cannot be combined with `-component`.

## Generated module and supported features

The output path supplied with `-o` is used exactly. Programs with `main` export a WASI `_start`
entry point and linear `memory`. Module initialization functions run before `main`, in dependency
order. Modules without `main` run their initialization functions when instantiated.

The backend supports scalar integer, boolean, and floating-point functions, calls, recursion,
branches, loops, and numeric globals. `print` and `println` support integers, booleans, floats,
and string literals. Pointer-to-string helpers (`tos2`, `vstring`, `vstring_with_len`,
`tos_clone`) lower through a WebAssembly `strlen` byte loop, so NUL-terminated buffers convert
without a C runtime.
WASI output uses `wasi_snapshot_preview1.fd_write`; `os.get_raw_line` and `os.get_raw_stdin` read
stdin through `wasi_snapshot_preview1.fd_read`; `crypto.rand` reads entropy through
`wasi_snapshot_preview1.random_get`, `os.args` reads the command line through
`args_sizes_get` and `args_get`, `os.environ`/`os.getenv` read the environment through
`environ_sizes_get` and `environ_get`, and `time` reads clocks through
`wasi_snapshot_preview1.clock_time_get` and sleeps through `poll_oneoff`. Main-module scalar
functions are exported
using their V names; imported functions use their qualified module name with dots replaced by
double underscores. An explicit `@[export: 'name']` attribute supplies the export name.

Rune literals retain their full Unicode code points in expressions and global initializers.
Integer literals retain their width until an operation or comparison selects its operand types,
including full-width constants in production optimization. Numeric assignments and arguments
convert to their declared types before optimization, for both direct calls and function values.
Floating-point unary negation preserves signed zero in both unoptimized and optimized output.
Floating-point constants retain their types and fractional parts in arithmetic, both in programs
with `main` and in modules without it.
Runtime shifts return zero when the count is negative or reaches the operand type width.
Constants and global initializers in moduleless scripts keep the script module scope after imports.
Implicit-main scripts retain imported functions called by their top-level statements. User
functions retain their bodies when their names overlap synthetic runtime helpers.

WebAssembly uses 32-bit pointers and target-specific SSA memory layouts. Control flow is emitted
from SSA basic blocks, with parallel copies on phi edges. Unsupported operations produce a compiler
error. Aggregate language features remain experimental. Dynamic arrays of primitive elements,
structs whose fields all have a lowering, options and results are supported; maps, fixed and
nested arrays, aggregate array elements, and structs holding an unlifted field type are not, and
still produce a compiler error rather than a wrong answer.
Result values such as `!int` support both a returned value and an `error(...)`
branch, and can be unwrapped with `or { ... }`. A valueless result `!` is supported too: it
carries only success or an error, and unwraps the same way.
Reading `err` inside an `or` block produces a compile-time diagnostic. A Result's `!` can
propagate to a Result-returning caller. When `!` would panic and print the error, compilation
reports that the error value is unsupported. Use `or { ... }` to handle the failure.

Floating-point calculations are supported. `f64.str` and `f32.str` give the same text as the C
backend: the shortest decimal digits that read back as the same value, in plain notation from
`0.0001` up to a million and in scientific notation outside that range. `string.f64` rounds to the
nearest value, and `string.f32` narrows that result. All of them are exact for every finite value.
Fixed float interpolation is rejected instead of returning a placeholder value.

Host functions can be declared in a `.wasm.v` file with a module import namespace:

```v
@[wasm_import_namespace: 'host']
fn WASM.read_value(address &u8, count i64) int
```

The host supplies `host.read_value` when instantiating the module. Scalar parameters and results
map to WebAssembly value types; pointers are 32-bit offsets into the module's linear memory.
Aggregate import parameters and results are rejected. Only called imports are emitted.
WebAssembly builds select `.wasm.v` sources and exclude other backend file families.

Runtime allocations use a zeroing bump allocator. Heap storage remains allocated for the module's
lifetime. Function calls use a separate 1 MiB stack in linear memory and trap if it is exhausted.
After a runtime trap, create a fresh instance before continuing execution.

The reserved export `__v_alloc(size: i32) -> i32` exposes that same allocator to the host.
It accepts an unsigned byte count, returns a 16-byte-aligned offset, zeroes the requested bytes,
and grows `memory` as needed. Oversized requests or failed growth trap. A zero-byte allocation
does not reserve storage and can return the same offset as a later allocation. There is no
individual free operation; release the instance to reclaim its memory. `memory`, `_start`, and
`__v_alloc` are reserved export names; a conflicting user export is skipped with a warning.

For buffers passed to exported functions, allocate through `__v_alloc` and write to `memory`:

```js
const e = instance.exports;
const ptr = e.__v_alloc(3) >>> 0;
new Uint8Array(e.memory.buffer, ptr, 3).set([20, 22, 7]);
```

Recreate memory views after calls that may allocate: growth can detach an old JavaScript buffer
or invalidate a native host's cached memory pointer. Do not pass native host pointers into WASM.
Hosts needing a custom allocator can reserve an arena with `__v_alloc` and manage allocations
within that arena, exposing their policy through ordinary host imports. This does not replace
V's internal allocator or let the host free V-owned objects.

For example, declare a callback in `buffer.wasm.v`:

```v
module main

@[wasm_import_namespace: 'host']
fn WASM.sum_bytes(ptr &u8, count int) int

pub fn sum_bytes(ptr &u8, count int) int {
	return WASM.sum_bytes(ptr, count)
}
```

Build with `./v -b wasm -o buffer.wasm buffer.wasm.v`, then instantiate with the named callback:

```js
let e;
const { instance } = await WebAssembly.instantiateStreaming(fetch('buffer.wasm'), {
  host: {
    sum_bytes(ptr, count) {
      return new Uint8Array(e.memory.buffer, ptr >>> 0, count).reduce((a, b) => a + b, 0);
    }
  }
});
e = instance.exports;
const ptr = e.__v_alloc(3) >>> 0;
new Uint8Array(e.memory.buffer, ptr, 3).set([20, 22, 7]);
console.log(e.sum_bytes(ptr, 3)); // 49
```

The callback above needs the instance's exported memory, so call it after instantiation, not
from a module `init()` function. A missing namespace or function causes instantiation to fail.

The focused tests instantiate generated modules with Node.js and exercise both unoptimized and
optimized SSA:

```sh
./v test vlib/v/gen/wasm/ssa_gen_test.v
V3_TEST_WASM=1 ./v vlib/v/compiler_tests/wasm_codegen_test.v
```

The compiler tests also run the add example under Wasmer when it is installed, and check host
callbacks, missing imports, memory growth, and allocations shared with V code.

## Emscripten output (needs the Emscripten SDK)

The native backend above emits a standalone `.wasm` module and never invokes Emscripten.
If you instead need Emscripten's JavaScript shell or HTML page, target `wasm32_emscripten`
explicitly. V then compiles the generated C with `emcc` from an activated
[Emscripten SDK](https://emscripten.org/docs/getting_started/downloads.html) on your `PATH`;
`-cc emcc` is the default for this target, and `-cc` can name another path to it:

```sh
./v -os wasm32_emscripten -o hello.html examples/hello_world.v
```

Without `emcc`, such a build fails with a message about installing the SDK. Checking a program
(`-check`) and emitting only C (`-o hello.c`) run no C compiler, so they work without
Emscripten installed.
