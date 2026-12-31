# V-generated Metal kernels for vgpu

This experimental variant has its own driver and compiler subset. Build it explicitly to
compare generated kernels with the [default handwritten Metal implementation](../README.md).
The regular `self -b gpu` command always uses the default implementation.

Experimental standalone V compiler for Apple Silicon with Metal, inspired by
[gpucc](https://github.com/kklemon/gpucc). It accepts a small subset of V.
The standalone compiler can rebuild itself. The full `cmd/v` compiler is still outside
this subset. The Metal tests compile individual launcher functions from `cmd/v`,
including the code that builds compiler options, selects shared compiler arguments,
removes environment variables, checks POSIX tool-cache permissions and splits process-guard
options. They also compile selected environment, path and memory mapping helpers from
`vlib/os` using the checked-in V declarations and function bodies.

Build the driver with Clang for the Objective-C Metal bridge. Run these commands from the
repository root on an arm64 Mac with the command line tools installed.

```sh
./vnew -cc clang -o /tmp/vgpu cmd/tools/vgpu/vkernels
/tmp/vgpu -o /tmp/hello.o examples/hello_world.v
/tmp/vgpu -o /tmp/hello examples/hello_world.v
/tmp/hello
./vnew -cc clang test cmd/tools/vgpu/vkernels/device/
./vnew -cc clang cmd/tools/vgpu/vkernels/main_test.v
```

The input can be a single script, a file with `fn main()`, or a directory containing one
`main` module. The bootstrap tool uses V's filename filters for directory inputs. An output name
ending in `.o` requests the raw arm64 Mach-O object. Other names request a linked executable.

## GPU self-builds

From the repository root on an arm64 Mac, run

```sh
./vnew -cc clang -o /tmp/vgpu cmd/tools/vgpu/vkernels
/tmp/vgpu -o /tmp/v_gpu self
/tmp/v_gpu self -o /tmp/v_gpu_next
/tmp/v_gpu_next -o /tmp/hello examples/hello_world.v
/tmp/hello
```

The first command builds the bootstrap tool. The second uses Clang to build the native
support object for Metal, file I/O and linking. Metal compiles
`standalone/driver.c.v` and its diagnostics module to an arm64 Mach-O object.
The linker combines these two objects, embedding a copy of the native support object
and the device sources for reuse.
The third command runs the newly linked compiler for the second build.

The tokenizer, generic specialization, union layout and array emission live in `device/*.v`.
At bootstrap, `kernel_gen.v` uses the V parser to translate these compiler functions to Metal.
It accepts a small subset of V with scalar operations, structs and explicit buffer arguments.
Use `@[noinline]` on device functions to keep Metal from duplicating their bodies at call sites.
The host parser only reads the embedded compiler sources. Metal tokenizes and compiles user code.

Each subsequent `self` reads the V driver and handwritten Metal kernels from the working tree.
It reuses the translated functions from the embedded `__vgpu_device` section.
The system linker links the fresh GPU-generated driver object with the embedded native
support and packages the same kernels for compiling programs outside the repository.
A failed compilation or link leaves the previous standalone executable intact.
These generations need the SDK and linker but can run without the bootstrap V compiler.
Repeat the initial bootstrap after changing the device V sources, generator, `metal.m`
or `standalone/runtime.m`.

With no `-o`, the standalone compiler writes `v_gpu` in the repository root.
Use `/tmp/v_gpu self -o /tmp/driver.o` to inspect the GPU-generated driver without linking.
The standalone reader groups ordinary V files before `.c.v` files. It selects macOS, Darwin
and Unix sources over matching `_default` files and skips tests, `_d_` files, other operating
systems, common incompatible architectures and JS, TS and WASM files. Both directory readers
use portable definitions and skip `.native.v`, `.arm64.v`, `.amd64.v` and `.rv64.v` files.
When a plain, non-generic function in a `.c.v` file repeats a portable function's exact
header, the GPU uses the portable body. This permits a single C backend override per
function. The header must match through the opening brace, including parameter names.
The standalone reader assumes no optional build defines. Use explicit input files when other
build selectors are needed.

## Supported subset

- Functions with up to 32 named parameters including the receiver, mutable arguments,
  and up to eight results. Forward calls and recursion work. Value-returning functions need
  a top-level return. Bind multiple results with a matching declaration, e.g. `a, b := pair()!`.
- `spawn work(arg)` launches a named V function on a Darwin pthread. The target can take
  immutable parameters and return either no result or one ordinary value. Spawned functions
  cannot be variadic, generic, unsafe or fallible. Call `.wait()` once on a thread handle
  or on an array of handles to collect results in launch order. A standalone `spawn`
  statement detaches the worker. Workers share the startup frame and referenced storage.
- `chan int{}` creates an unbuffered channel. A positive `cap` in `chan Job{cap: n}` creates
  a bounded FIFO. Send with `jobs <- job` and receive with `job := <-jobs`. The generated
  program uses libdispatch semaphores for blocking and synchronization. Channel payloads
  and thread results support integers, strings, booleans, enums, structs, struct references
  and one-dimensional arrays of these types except enums. A channel can carry a reply
  channel of integers, strings or booleans, as in `chan chan bool`. Channel closing and
  `select` are unsupported. An array initializer such as `[]thread int{cap: n}` evaluates the
  capacity hint but still copies the array on append.
- A final variadic parameter such as `dirs ...string` receives an array. Pass individual
  arguments, omit the tail or supply a single array with `...parts`.
- Single-parameter generic functions and methods accept explicit scalar type arguments,
  for example `first[int](values)`. Signatures can use `T` or `[]T` with integer, floating-point,
  boolean, string, rune or `voidptr` types. Calls inside a generic can forward `[T]`.
  Use `${T.name}` inside a string to include the concrete type name. Integer specializations support
  `T(n)`, `T{}` and `sizeof(T)`. Type inference and calls with `&T` are unsupported.
  Instances share the declaration's instruction space and count toward the declaration limit.
  Compile-time branches can test scalar types with `is`, `!is`, `in` and `!in`, including
  `$int`, `$float` and `$pointer` categories. For example, `$if T in [u8, u16, $pointer] { ... }`
  matches either integer width listed or `voidptr`. Exact tests distinguish `uint` from `u64`
  and `rune` from `int`.
- Structs with one to nine type parameters and functions with two to nine parameters
  accept explicit lists of simple type names. A single-parameter factory can return a
  generic struct. Methods on ordinary structs can also take explicit type arguments
  such as `picker.pick[int, string](42, 'yes')` in the same module.
  For example, `Pair[string, int]` specializes `struct Pair[K, V]` and methods declared on
  `Pair[K, V]`, including mutable and reference receivers. Functions can reorder and forward
  parameters in return types, constructors and calls. The device expands up to four distinct
  type combinations per declaration. The expanded tokens must fit in the declaring file's allocation
  of one slot per source byte. Nested type arguments and inference are unsupported.
- Method-only interfaces such as `v.backend.Backend` accept structs and struct references
  with matching methods. Convert explicitly with `Backend(value)`, or supply the value
  where an interface is expected, including array elements, arguments, fields and returns.
  Dispatch uses a receiver and method addresses in declaration order. Each interface can
  declare up to 255 methods with immutable receivers and parameters and zero or one result,
  including `!` and `?` returns. Interface fields, embedding and mutable methods are unsupported.
- Named V functions as values, including callback parameters and struct fields.
  Named callback types such as `type Handler = fn (string) bool` work across modules. Callbacks
  accept immutable arguments and return zero or one value. Their signatures must match,
  including any `?` or `!` marker. Guards, propagation and `or` work as for direct calls.
  Check nullable callbacks against `unsafe { nil }` before calling them.
- `int`, `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `uint`, `u64`, `bool`, strings and
  rune literals containing one UTF-8 scalar. The GPU subset represents `rune` arguments
  and results as integer code points. Printing them directly produces a number.
  Escapes include `\n`, `\r`, `\t`, escaped quotes, backticks, dollar signs and backslashes.
  Raw strings such as `r'abc'` preserve newlines, backslashes and dollar signs literally.
  `@VEXEROOT` yields the directory used to resolve `vlib` at compile time. The bootstrap tool
  uses its V repository root. The standalone compiler uses its working directory.
  Append a literal suffix as in `@VEXEROOT + '/vlib/time/tzdata/zoneinfo.zip'`.
  Use `$embed_file('data.txt').to_string()` as an expression or a string constant.
  Paths are relative to the declaring file or start with `@VEXEROOT/`. Use a literal
  path without escapes or interpolation. Files must contain no NUL bytes. Together the
  embedded strings, including terminators and padding to four bytes, can occupy up to 32 MiB.
  Compression, `.to_bytes()` and interpolation of embedded constants are unsupported.
  String constants can join literals with `+` across lines. The device emits a single
  literal for the whole sum, including when it appears in a braced interpolation.
  Braced interpolation accepts string constants such as `${module_name.flag}`.
  Decimal, octal and hexadecimal integers default to signed 64-bit `int` on Darwin arm64.
  Decimal literals may use underscores between digits, as in `1_000_000`.
  Use a cast such as `i32(-2147483648)`, `u32(0o700)` or `u8(0xff)` for other widths or
  signedness. The types `i64`, `uint` and `u64` also use 64 bits. Byte, 16-bit and `i32`
  arithmetic wrap at the selected width. Mixed `int` and `i32` operations widen to `int`.
  Mixed `u32` and `u64` operations widen to `u64`.
  Arithmetic, bitwise `&`, `|` and `^`, comparisons, `!`, short-circuit `&&` and `||` are supported.
  Use `|=` for bit masks. Left shifts accept a literal count or a local decimal constant.
  Right shifts accept integer expressions and preserve the sign of signed values. Keep counts
  below the 32- or 64-bit width. An out-of-range right shift traps at runtime.
- `f32` and `f64` support casts, unary minus, `+`, `-`, `*`, `/` and comparisons.
  The GPU rounds decimal literals such as `0.5` and `1.25e-2` to the nearest binary value.
  The digits before scaling and the scaled numerator and denominator must fit in `u64`.
  The compiler reports `unsupported floating-point literal` for malformed or larger values.
  Generated arm64 code performs the arithmetic. Native C float arguments and results are
  unsupported.
- Local declarations, assignment, integer updates, `if`/`else if`/`else` statements, and
  `if` expressions in assignments and returns. Loops support conditions, integer ranges,
  and array or string iteration with an optional index, including `break` and `continue`.
  An unconditional loop uses `for { ... }`. A label such as `outer: for { ... }` allows
  `break outer` or `continue outer` from a nested loop. A `defer` block is accepted only
  when empty or when compile-time conditions exclude all its statements.
- String comparisons, `.len`, `.starts_with()`, indexing and slicing. String indices count
  UTF-8 bytes. Indexing and iteration yield `u8` values. Slices copy their bytes.
  Strings are NUL-terminated and cannot contain embedded NUL bytes.
  Concatenate strings with `+`. The `.replace()` method accepts two single-byte ASCII literals.
  A constant initializer can replace bytes in a local or imported string constant and append
  literal suffixes, as in `os.wd_at_startup.replace('\\', '/') + '/'`.
- Array literals, indexing, slicing, `.len`, `.clone()`, append, nested arrays, and
  `in` and `!in` for arrays of strings, integers or enums.
  Internal `array` parameters in `builtin`, `os`, `strconv` and `sync` accept dynamic arrays of
  integers and booleans. They receive a packed copy with `.len`, `.element_size` and
  `.data` (in an `unsafe` block). Changes to the copy do not affect the source array.
  Maps accept `string`, `int`, `u32` or `u64` keys and support lookup, assignment, length,
  membership and deletion by key. Values can be integers, booleans, strings, enums, structs
  or dynamic arrays of these types. Maps also store channels carrying integers, strings
  or booleans, such as `map[u64]chan bool`. Read-only map arguments accept `&map[K]V`.
  Local and imported integer aliases also work as keys, as in `map[flat.NodeId]string`.
  These maps hold built-in integers, strings, booleans or dynamic arrays of those values.
  Iteration preserves the key alias. Use `g.items.delete(id)` on a mutable map field.
  A field such as `used_fns &map[string]bool = unsafe { nil }` can borrow a local map
  with `state.used_fns = &names`. Check `isnil(state.used_fns)` before reading `.len` or
  looking up an entry with `(*state.used_fns)['main']`. Reassigning the original map
  updates the borrowed view. Functions can also return a map reference.
  The value can also be a string-keyed map of these types,
  as in `map[u32]map[string]bool`. Inner maps with `int`, `u32` or `u64` keys can hold
  built-in integers, booleans, strings or dynamic arrays of those values.
  Missing keys yield the struct defaults or an empty
  collection for struct or collection values. A single-expression fallback
  such as `counts[key] or { 42 }` runs only when the key is absent.
  Use a guard like `if item := items[key] { ... }` or an `or` block when looking up a sum
  value, a channel or a reference to a sum or struct. The guard checks key presence
  even when the stored value is zero. A loop like `for key, value in items { ... }` visits
  entries in insertion order. Updating an existing key preserves its position.
- Literal constants and arithmetic on numeric constants, including forward references
  and imported constants. Integer constants can shift left by a literal or local decimal constant.
  Constant arrays accept integer expressions starting with a literal, string literals and
  local or imported string constants. Add `!` after the closing bracket for fixed literal arrays.
  The driver sets no user defines, so `const limit = $d('limit', 200)` uses the integer literal.
  The same default works inside casts and arithmetic, as in `int($d('size', 1)) * 1024`.
  An initial integer cast sets the element width, including for fixed arrays of rune literals.
  A constant array starting with a function call, enum member or
  imported constant takes its element type from the first value and runs once during startup.
  Constant maps accept string literal keys and values of one kind
  (strings, nonnegative integers, booleans or nonempty arrays of string literals).
  The entry point builds these maps, default struct values such as `const empty = Node{}`
  and references such as `const settings = &Settings{}` once.
  A constant may call a local zero-argument function returning one ordinary value.
  Constants can also call local or imported functions with one or more string literal
  arguments, as in `const key = make_key('builtin', 'map.set')`.
  The generated entry point evaluates these calls once before `main`, ordering dependencies
  through direct calls. The dependency check includes calls in conditional branches.
  Indirect calls are checked at runtime.
  Integer aliases such as `type Duration = i64` support methods. The compiler uses the
  declared alias for method lookup and the underlying integer width for arithmetic.
  Named byte arrays such as `type Builder = []u8` support conversion from `[]u8`,
  array operations and methods, including mutable receivers.
  Dynamic arrays have no spare capacity. A standalone `if a.len < a.cap` branch is
  unreachable, including the hinted capacity and slice guard in `strings.Builder`.
  The compiler omits that branch and emits the ordinary append path.
  Enums count from zero unless a member specifies an integer literal or a local integer
  constant initialized with a literal. The next member continues from that value.
  Enum members may also use supported Darwin constants, including `C._IOFBF`, `C._IOLBF`
  and `C._IONBF` for file buffering.
  Enum fields accept defaults such as `status State = .ready`. Enums can have methods
  and a byte backing type, as in `enum Kind as u8 { first last }`.
  The members of an `@[flag]` enum have successive power-of-two values (up to 32 bits).
  Integer fields can use a local or imported constant of the same type. For example,
  `node flat.NodeId = flat.empty_node` uses a public constant from the `flat` module.
- The GPU resolves `ChanState`, `AttributeKind`, `VAttribute`, `StrIntpType` and `ArrayFlags`
  from their public declarations in `vlib/builtin`. The standalone driver reads those files
  relative to its working directory when the names occur in source. An imported module can
  declare its own type with the same name. A qualified name only searches the named module.
  Redeclaring one of these types in `main` reports `cannot redeclare a built-in type`.
- Sum types with up to 32 distinct variants support integers, booleans, strings, enums,
  structs and arrays. Wrap values explicitly with `Value(item)` or pass a variant where a
  sum is expected in an argument, return, assignment or field. Each box contains a tag
  and one payload slot. An immutable `&Value` borrows the box.
  A sum field can default to a local constant that boxes a named value, as in
  `const empty = types.Type(types.void_)`. The box is initialized once at startup.
  A constant such as `const empty_type = &builtin_void_type` borrows an existing sum box.
  Exported constants can initialize fields such as `return_type &types.Type = types.empty_type`.
  A sum reference field can also default to `unsafe { nil }`. Check the reference against
  `unsafe { nil }` before dereferencing it.
  Test a variant with `is` or `!is`. A failed `as` cast traps at runtime.
  For an immutable local, `if x is Leaf && x.value > 0` narrows `x` in the right operand
  and the true branch.
- A `match` statement or single-expression arms in a value-producing `match` evaluate the
  subject once. Use variant types for sums and `.member` for enums of up to 256 members.
  Separate alternatives with commas. Cover every case or finish with `else`. A single
  variant arm narrows an immutable local to its payload for the duration of that arm.
- Files marked `@[has_globals]` can declare storage such as `__global words = [16]u64{}`.
  They can also initialize globals with a zero-argument function call.
  Typed declarations such as `__global count int` and `__global path [4096]u8` start at
  zero. Assign integers, booleans, pointers and callbacks directly, and write individual
  fixed array elements with bounds checks. A typed global such as `__global pages [n]voidptr`
  may use a length constant declared later in the same module.
  A global struct such as `__global state State` runs its default constructor once.
  Assign mutable fields or replace the value with `state = State{}`. A saved `&state`
  continues to point to the same storage. A prior value copy retains its old fields.
  Typed dynamic arrays start empty and accept an explicit initializer such as
  `__global ids []u32 = []u32{}`. Inferred bindings stay read-only.
  Spawned workers inherit the entry thread’s storage.
  The entry point initializes storage before running each module's `fn init()` once,
  with imported modules first. Globals, call-initialized constants and module initializers
  share a limit of 255 startup slots.
  For Darwin mutexes, mark `__global lock C.pthread_mutex_t = C.PTHREAD_MUTEX_INITIALIZER`
  with `@[cinit]`. The generated startup code allocates the storage once and calls
  `pthread_mutex_init` with default attributes before module initialization.
  Borrow `&lock` for C calls taking `voidptr` or `&C.pthread_mutex_t`. Mutexes cannot be copied.
- Fixed arrays of `int`, `i8`, `i32`, `u8`, `u16`, `u32`, `u64`, `bool`, `string`, `voidptr`
  and `thread` accept decimal lengths from 1 to 131072. Rows inside dynamic arrays have a
  limit of 32768 elements. A length may also name an earlier constant in the same module
  defined by a decimal literal or a left shift such as
  `const shard_count = 1 << shard_bits`, where `shard_bits` is an earlier decimal constant.
  Mutable locals and arguments support checked element assignments. String elements start empty.
  One-dimensional fixed arrays of local integer aliases accept lengths from 1 to 256.
  Elements keep their alias for method calls.
  One-dimensional fixed arrays of sum types accept lengths from 1 to 4096. The sum type can
  be local or imported. Initialize a local array with `[2]Value{init: Value(index)}` or a fixed
  literal such as `[Value(1), Value('two')]!`. An empty sum array literal requires `unsafe`.
  In a zero-initialized struct, untouched sum array elements match no variant.
  Copying the struct copies its direct fixed arrays, so indexed writes are independent.
  Use `unsafe { [4096]voidptr{} }` for null pointers.
  Use `[3]int{}` to zero-initialize an array or `[-1, -1, -1]!` for a literal of up to
  4095 elements. Slicing produces a dynamic array.
  Two-dimensional fixed arrays such as `[16][8]u64` accept lengths from 1 to 1024 on each
  axis. Each index has its own bounds check. Fixed arrays support `init:` with an implicit
  `index` for the current dimension. For example, `[2][3]int{init: [3]int{init: index}}`
  creates two independent rows. Use `[][8]u64{len: n}` for a runtime row count.
  Integer elements support `+=`, `-=` and `|=`. Use `~` for bitwise complement.
  For fixed `u64` arrays, `unsafe { voidptr(&words[0]) }` passes a bounds-checked element
  address to native code. Fixed `i32` arrays use four bytes per element, so a mutable
  `[2]i32{}` can receive two descriptors from `C.pipe(&fds[0])`.
- Unions of integers, floats, booleans, runes and `voidptr` share one zero-initialized slot.
  A literal can set one member. A write to a narrower member preserves the remaining bytes.
  Read union fields inside `unsafe` blocks. `sizeof` on a local union type reports the width of
  its largest member. Field defaults, embedding and fixed arrays of unions are unsupported.
- Structs with named field initialization, field access, assignment to `mut:` fields
  on mutable locals or arguments, and integer, rune, string, boolean or nil defaults.
  Structs support up to 512 fields. Only the first 64 may be marked `@[required]`.
  Struct literals must supply each required field. In a `.c.v` file, struct
  references and pointer fields such as `&u32` and `voidptr` can default to `nil`. In other
  files use `unsafe { nil }`.
  Floating-point fields accept decimal literals, including negative values. Callback fields
  accept local or imported functions with matching signatures as defaults.
  Field defaults may call a zero-argument function in the same or an imported module.
  A reference default such as `memo &Memo = &Memo{}` allocates a new record per instance.
  A reference field can also default to a local constant like `const shared_ptr = &empty`,
  where `empty` is a constant initialized with `Item{}`. Instances share that address.
  Integer defaults may name a local `int` constant or multiply integer literals.
  A struct may embed one leading local struct. Its fields support initialization and read
  access through the outer struct. Use the embedded name to call its methods, for example
  `info.FileMode.bitmask()`.
  Methods accept value, read-only reference and mutable receivers.
  Call mutable methods on mutable variables. A struct marked `@[noinit]` can only be
  constructed in its defining module.
  Use `&Type{...}` to create a record reference. In an `unsafe` block, a reference can write
  mutable struct reference and `voidptr` fields. Use `&queue.head` to take the address of a
  mutable `&Node` field. The resulting `&&Node` supports `*link`, `*link = node` and
  `&(*link).next` inside `unsafe`. Keep the owning record alive and avoid replacing it while
  a field address is in use. A `voidptr` can carry the address back to an explicit
  `&&Node(ptr)` cast. Dynamic arrays such as
  `[]&module_name.Item` can store these references. Use `[]voidptr` for opaque pointers.
  Append a null pointer with `ptrs << unsafe { nil }` or `ptrs << unsafe { voidptr(nil) }`.
  Structs can carry `@[heap]` or specify a power-of-two alignment up to 64 bytes with
  `@[aligned: 64]`. Each field still occupies an eight-byte slot.
- Inside `unsafe`, pointers to `string`, `voidptr` and integer aliases such as
  `type NodeId = i32` support dereferencing and unchecked indexing. The caller must keep
  the storage alive and supply a valid index. A pointer such as `&NodeId(raw)` uses the
  alias's underlying width. String slots use the GPU compiler's internal representation.
- Fixed arrays of 1 to 256 local structs support numeric and boolean fields without explicit
  defaults, embedding or required fields. The elements occupy contiguous storage with a stride
  rounded up to the struct alignment. Use `[2]Shard{}`, an `init:` expression or a fixed literal.
  Assigning an element copies its fields. Copying a local struct with a direct fixed array of
  structs gives the copy its own elements. Bounds checks apply to reads, writes and addresses
  such as `&c.shards[i].value` for a `u64` field passed to a function.
- Calls to functions and methods marked `@[unsafe]` require an explicit `unsafe` block.
  The block can contain statements or a single expression. Bounds checks remain active,
  including in functions marked `@[direct_array_access]`. The `@[ignore_overflow]` attribute
  leaves wrapping integer arithmetic unchanged.
- In files with a module declaration, `$if` and `$else` can select imports and declarations.
  They also select constant initializers, statements and single expressions.
  The target is `macos` and `arm64`. The predicates `windows`, `linux`, `ios`, `solaris`, `amd64`,
  `i386`, `prod`, `test`, `native`, `js`, `wasm`, `tinyc`, `freebsd`, `prealloc`, `freestanding`,
  `syscalls` and optional defines are false.
  Conditions can use parentheses, `!`, `&&` and `||`. The compiler omits calls marked
  `@[if flag ?]` or `@[if race ? || vrace ?]` on plain functions with immutable arguments
  and on immutable methods without explicit arguments. These functions return no value.
  Arguments to omitted calls are checked but never evaluated. The target accepts the
  `noalloc`, `no_profile` and `no_trace` attributes. It emits no profiling or tracing hooks.
- Call non-generic static struct methods with `Time.new(t)` or `time.Time.new(t)`.
  Static methods have a separate scope from module functions and instance methods.
- Struct values with a declared equality method like `fn (a Pair) == (b Pair) bool`
  use it for both `==` and `!=`. A declared `<` method supplies all four ordering comparisons.
  A binary `-` method can return an integer or integer alias such as `time.Duration`.
  The compiler accepts `@[deprecated_after: '...']` and `@[json: '...']` metadata without
  emitting deprecation warnings or generating serialization code.
- Optional integers (`?int`, `?i64`), strings, enums and sum types support guards, comparison
  to `none` and single-expression `or` fallbacks. A present zero or empty string passes the guard.
  Optional sum types such as `?types.Type` work in fields, parameters and local variables.
  Arrays and variadic parameters of optional sums are unsupported.
  A function returning an option can unwrap an optional value with `value or { return none }`.
- Options and results with `none`, `error(message)`, `error_with_code(message, code)`
  and matching propagation. Built-in `IError` values provide `.msg()` and `.code()`.
  A struct with a leading embedded `Error` can be returned as an `IError` or as a failure.
  Its public `.msg()` and `.code()` methods override the empty message and zero code.
  Single values, array indexing and string indexing accept single-expression `or` fallbacks.
  A result fallback can inspect `err`.
  Use `if value := call() { ... }` to bind an option or result on success.
  The `else` arm of a result guard can inspect `err`. Optional error and struct fields
  and locals support `?IError(none)` or `?Item(none)`, comparison with `none`, guards
  and `or` fallbacks.
- `println` with integer, floating-point, boolean or string values. Float formatting uses
  Darwin `printf` and can differ from the standard compiler in precision and exponent notation.
- Simple imports such as `import lib.maths` with calls to public functions like
  `maths.product()`. The host looks under the program directory, then `vlib` (relative to
  the working directory for the standalone compiler). Imported files must declare the
  module named by the final path component. An alias such as `import lib.maths as numbers`
  changes the qualifier in that file to `numbers` and preserves the module identity.
  A selective import such as `import lib.maths { product, Entry }` makes public functions
  and types available by name in that file. Both `product()` and `maths.product()` refer to
  the same declaration. Separate names with commas. A trailing comma is optional.
  Constants still require a qualifier. Duplicate selections and conflicts with local
  module declarations are rejected.
- A directive such as `#flag darwin @VEXEROOT/vlib/os/execute_capture_nix.o` adds a prebuilt
  object to the link. The device selects `darwin` and `macos` and returns path spans alongside
  the Mach-O object. The bootstrap resolves paths under the V source root. The standalone
  compiler uses the current directory, as for `vlib`. Raw `.o` output omits these dependencies.
  The platform prefix is optional for `#flag @VEXEROOT/path/name.o`.
  Direct `#flag @VMODROOT/...` dependencies accept `.o` and `.c` paths. A C source path
  selects the adjacent prebuilt object, e.g. `run_signals_nix.c` selects `run_signals_nix.o`.
  A quoted `#insert "@VEXEROOT/path/name.h"` requires `path/name.o` to export the functions
  declared in V, except for the native cache binding below. The device only reads the path.
  Linking requires the objects to exist. The compiler does not build C sources for them.
- Explicit `fn C.name(...)` declarations accept named or unnamed parameters.
  C calls support up to 16 arguments including an optional `...int` or `...voidptr` tail.
  Darwin arm64 passes the first eight fixed arguments in registers. Additional fixed arguments
  use naturally aligned stack slots. Variadic arguments use eight-byte stack slots.
  Arguments and results may be integers, booleans or opaque pointers (`&C.Name`, `voidptr`,
  `&int`, `&i32`, `&u32`, `&u8`, `&u16`, `&&u16`, `&u64`, `&char`). Native functions returning
  `int` or `i32` use the 32-bit C ABI. Use `i64` for signed 64-bit native results.
  Pass C literals such as `c'abc'` to `&char` parameters.
  In an `unsafe` block, `&char(s.str)` borrows a V string's bytes and
  `cstring_to_vstring(ptr)` copies a non-null C string into new storage.
  Append C string pointers to `[]&char{}` and terminate the vector with `&char(unsafe { nil })`.
  Its `.data` supplies a native `&&char` argument.
  V declarations of `struct C.Name` may have `@[typedef]`, scalar or pointer fields, named
  callback fields and fixed arrays of integers or `char`. These fields may use integer aliases
  and named array lengths from the same module. The compiler accepts `<dirent.h>`.
  C records other than the atomic, pthread and Darwin time layouts below remain opaque.
  C signatures accept Darwin Mach port names `C.host_t` and `C.task_t` as 32-bit unsigned values.
  The target skips the Linux-only `<sys/timerfd.h>` include and accepts the time module's
  LegacySupport include path without opening any headers.
  The caller must declare the correct ABI. The target defines the Darwin error numbers
  `C.EPERM`, `C.ENOENT`, `C.EACCES`, `C.EEXIST` and `C.ENOTDIR`, plus the `C.FIONREAD`
  request for `C.ioctl`. A C call can borrow a mutable local `int` as a `voidptr` using `&n`.
  It also defines `C.STDIN_FILENO`, `C.STDOUT_FILENO` and `C.STDERR_FILENO`.
  Repeated declarations share a symbol when their signatures agree.
- Darwin V structs can hold `C.pthread_mutex_t`, `C.pthread_rwlock_t`, `C.pthread_cond_t`,
  `C.pthread_rwlockattr_t` and `C.pthread_condattr_t` fields. Each instance owns separate
  storage. Initialize and destroy it explicitly using the matching pthread calls. Pass
  `&m.mutex` directly to the C call. Use a mutable reference to share a lock across methods.
  Reading or copying the opaque field as a value is unsupported. Darwin keeps its default
  scheduling policy for `pthread_rwlockattr_setkind_np`, which returns zero. The target
  defines `C.PTHREAD_PROCESS_PRIVATE`, `C.PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP`
  and `C.ETIMEDOUT`. Explicit C functions accept `@[noalloc; trusted]`.
- The GPU lowers the V declarations of `C.atomic_load_*`, `C.atomic_store_*`, exchange,
  compare-exchange (weak and strong), fetch-add and fetch-subtract directly to ARM64 for
  `byte`, `u16`, `u32`, `u64` and `ptr`. Failed comparisons update the expected value.
  Both forms retry a lost reservation. Mutable `u32`, `u64` and `i64` locals can be borrowed
  by the corresponding pointer parameters in V wrappers.
  The target emits a full barrier for
  `C.atomic_thread_fence` and a yield instruction for `C.cpu_relax`. No C header is read.
  A `C.atomic_uintptr_t` field provides zero-initialized storage. Pass its address to an
  atomic operation with `voidptr(&ch.write_adr)` in a `.c.v` file or an `unsafe` block.
  In a `.c.v` file, the first argument of a matching-width atomic operation can take
  `&m.inited` directly for a `u32` or `u64` field. Calls accept nonnegative `u32` literals.
  Use naturally aligned storage of the matching width and keep it alive during access.
  `IError` fields can default to `none`. Test them with `is none` or `!is none`.
- Borrow a mutable `int` or `i32` local for a matching output parameter with `&n`.
  The pointer must stay within the lifetime of the local. The Darwin `os.wait4` wrapper
  uses an `if` expression to select a local `&i32` or a typed nil pointer. In an `unsafe`
  block, `*status = value` writes the pointee's declared width and `&C.rusage(ptr)`
  converts a `voidptr` to a named C pointer.
- Darwin `C.timespec{}` and `C.timespec{seconds, nanoseconds}` locals occupy two adjacent
  64-bit slots. Read `.tv_sec` and `.tv_nsec`, assign a new value, or pass the address to
  `C.nanosleep`. The target recognizes `<time.h>`, `C.EINTR` and `type C.time_t = i64`.
  A literal zero can supply a null pointer for a named C pointer argument as in `C.time(0)`.
  Mutable timespec fields support assignment, `+=`, `-=`, `++` and `--`.
- The Darwin target also knows the layouts of `C.tm`, `C.timeval` and
  `C.mach_timebase_info_data_t`. Their V declarations must match the field names, order and
  widths in `vlib/time`. Named initializers zero omitted fields. V functions can pass and return
  these records and `C.timespec` by value. C functions take pointers to the records.
  Use `&local` for a borrowed record and `voidptr(&seconds)` for the `i64` input to
  `C.gmtime_r` or `C.localtime_r`. The target defines `C.CLOCK_REALTIME` and
  `C.CLOCK_MONOTONIC`. A constant can call a zero-argument C function at startup.
- Darwin mapping calls use explicit V declarations. The target recognizes the
  `<sys/mman.h>` directive, signed 64-bit `C.ptrdiff_t`, `C.MS_SYNC`, `C.PROT_READ`,
  `C.PROT_WRITE`, `C.MAP_SHARED`, `C.MAP_PRIVATE`, `C.MAP_ANON` and `C.MAP_FAILED`.
- The Darwin signal binding recognizes the exact `v_signal_with_handler_cast` directive
  in `vlib/os/signal.c.v` and its V declaration. The GPU emits a native `signal` call for
  `fn (Signal)` callbacks. Cast a returned handler back to its declared callback type after
  checking `C.SIG_ERR`. Signal callbacks must follow POSIX signal safety rules.
  The target supports `C.SIG_BLOCK`, `C.EINVAL`, thread-local `C.errno`, signal masks via
  `&u32` and `#flag -lpthread` through libSystem. Call statements can discard errors with
  `or {}`. The target accepts `@[trusted]` on explicit `fn C.name(...)` declarations.
  Other C macro definitions remain unsupported.
- For the driver's `native_object_cache.h` insert and matching V declaration of
  `C.v_native_object_cache_publish`, the GPU emits a Darwin `link` call. Publication returns
  zero on success and the system error number on failure, preserving an existing destination.
- The GPU emits a zero-timeout Darwin `poll` call for the `@DIR/fd_poll.h` directive with
  `C.v_os_fd_poll_revents` and for `@VMODROOT/vlib/v/cmdexec/cmdexec_poll.h` with
  `C.v_cmdexec_poll_revents`. The latter keeps the separate `cmdexec_wait.o` link dependency.
  The target defines `C.POLLIN`, `C.POLLERR`,
  `C.POLLHUP` and `C.POLLNVAL`, plus `C.O_CREAT`, `C.O_RDONLY`, `C.O_RDWR`, `C.LOCK_EX`
  and `C.LOCK_NB`. The compiler never opens or preprocesses C headers.

For the file lock helper, build the adapter from the repository root before linking.

```sh
xcrun clang -arch arm64 -mmacosx-version-min=11.0 -I. -c \
  cmd/tools/vgpu/vkernels/standalone/filelock.c \
  -o vlib/os/filelock/filelock_helpers.o
```

The compiler still lacks general support for generics, compile-time constructs, interfaces,
complex constant expressions and the standard library. Syntax and type checks are partial.
The native subset uses its own internal calling convention and process-lifetime storage.
Dynamic arrays and structs use pointer-sized slots. Appending copies the array.
Comparing two struct references checks field values for nonempty structs containing only
integer, boolean and enum fields. Other struct references compare by address.
Maps use a linear search. Out-of-bounds array or string access without a fallback traps.

The limits are 32 MiB of padded input, 65536 declarations, 64 locals per function including
parameters and loop temporaries, 32 nested statement blocks and 64 expression operators.
The text section must fit the signed arm64 branch range of 128 MiB. Device compilation
errors stop the build. There is no fallback to the standard compiler.

## Execution

The V driver reads files and passes the bytes and offsets to Metal. The Objective-C bridge
compiles the compute kernels at runtime and submits five ordered dispatches.

1. One worker per file tokenizes its byte range and selects active declarations.
2. A single worker finds concrete type arguments, expands generic structs and methods,
   reserves type identities, resolves imports and constant dependencies,
   and indexes signatures and body spans. It reuses the object buffer for the name table.
   Explicit generic calls reserve one body worker per declaration and concrete type.
   Missing imports request a path by source span. The host appends the files and resubmits.
3. One worker per function parses statements, resolves locals and calls, and emits arm64
   instructions. The expression parser uses an explicit operator stack.
   When a selected expression needs an embedded file, the device requests its path by
   source span. The host supplies opaque bytes separately from source files and resubmits.
4. A single worker keeps generic instances referenced by emitted calls, computes text and
   relocation offsets, orders startup calls and writes Mach-O metadata.
5. One worker per function resolves calls and callback addresses and writes instructions
   and relocations directly into the object. Workers also copy embedded data to the end of
   the text section. The host receives the final object or a diagnostic.

The host writes the object and invokes Apple's `ld` with libSystem when linking is requested.
No host compiler processes the input program. The V functions in `device/` and the device
code in `frontend.h`, `arm64.h` and `macho.h` share the same buffer layout. Metal address spaces and
entry points live in the two `.metal` files. A future CUDA implementation needs its own
dispatch bridge, address space definitions and kernels calling the same device routines.
The target architecture and object format are independent of the compute API.
