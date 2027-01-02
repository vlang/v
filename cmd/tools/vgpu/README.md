# vgpu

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
./vnew -cc clang -o /tmp/vgpu cmd/tools/vgpu
/tmp/vgpu -o /tmp/hello.o examples/hello_world.v
/tmp/vgpu -o /tmp/hello examples/hello_world.v
/tmp/hello
./vnew -cc clang cmd/tools/vgpu/main_test.v
```

The input can be a single script, a file with `fn main()`, or a directory containing one
`main` module. The bootstrap tool uses V's filename filters for directory inputs. An output name
ending in `.o` requests the raw arm64 Mach-O object. Other names request a linked executable.

For the optional compiler that translates V device functions to Metal, see the
[V kernel experiment](vkernels/README.md). Its supported V subset differs from this one.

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
and the device sources for reuse. When `xcrun` can find both `metal` and `metallib`, the
bootstrap also precompiles and embeds the Metal library. The standalone compiler loads
that library directly. If it is absent or incompatible with the device, Metal compiles
the embedded source. A self-build reuses the library only for identical kernel sources.
After editing kernels, repeat the initial bootstrap to create a new precompiled library.
Both drivers reuse the Metal command queue, compute pipelines and shared buffers across
import passes. Each buffer grows independently as files arrive. The standalone driver writes
the object directly from shared storage, excluding linker spans and spare capacity.
The `x2` option runs the newly linked compiler for the second build.

Each subsequent `self` uses the V driver and Metal kernels from the working tree.
The system linker links the fresh GPU-generated driver object with the embedded native
support and packages the same kernels for compiling programs outside the repository.
A failed compilation or link leaves the previous standalone executable intact.
These generations need the SDK and linker but can run without the bootstrap V compiler.
Repeat the initial bootstrap after changes to `metal.m` or `standalone/runtime.m`.

With no `-o`, both self commands write `v_gpu` in the repository root and leave `v` alone.
Use `/tmp/v_gpu self -o /tmp/driver.o` to inspect the GPU-generated driver without linking.
Both directory readers skip JS, TS, WASM and architecture-specific assembly variants
(`.amd64.v`, `.arm64.v`, `.rv64.v`). They still accept `_arm64.v` platform files.
Both readers group ordinary V files before `.c.v` files. When `name.v` and `name.c.v`
define the same non-generic free function, Metal uses the portable definition in `name.v`.
Functions unique to `name.c.v` remain available. Duplicate definitions within one file
or across unrelated files are errors. The standalone reader handles platform defaults.
It selects macOS, Darwin and Unix sources over matching `_default`
files and skips tests, `_d_` files, other operating systems and common incompatible architectures.
It assumes no optional build defines. Use explicit files for other build selectors.

## Supported subset

- Functions with up to 32 named parameters including the receiver, mutable arguments,
  and up to eight results. Forward calls and recursion work. Value-returning functions need
  a top-level return. Bind multiple results with a matching declaration, e.g. `a, b := pair()!`.
  Lists such as `kind, path := fields[0], fields[1]` declare up to eight locals, and
  `mut lo, mut hi := 0, items.len` makes them mutable. Assign existing mutable locals with
  `a, b = b, a` or `a, b = pair()`. All values are evaluated before any local changes.
  Use `_` to ignore a value. An `or` block after the call exits or gives a value for each name,
  as in `name, size := parse(text) or { '', 0 }`, and must end the statement.
- `spawn work(arg)` launches a named V function on a Darwin pthread. The target can take
  immutable parameters and return either no result or one ordinary value. Spawned functions
  cannot be variadic, generic, unsafe or fallible. Call `.wait()` once on a thread handle
  or on an array of handles to collect results in launch order. A standalone `spawn`
  statement detaches the worker. Workers share the startup frame and referenced storage.
  A struct or sum reference can be passed as `voidptr(args)` without an unsafe block.
  A worker can return a map with `string`, `int`, `u32` or `u64` keys and integer, string or boolean
  values. For example, waiting on a `thread map[string]bool` returns a `map[string]bool`.
  Workers returning `voidptr` can be joined individually or as `[]thread voidptr`. Use
  `_ = threads.wait()` to wait for all workers and discard their return values.
- `chan int{}` creates an unbuffered channel. A positive `cap` in `chan Job{cap: n}` creates
  a bounded FIFO. Send with `jobs <- job` and receive with `job := <-jobs`. The generated
  program uses libdispatch semaphores for blocking and synchronization. Channel payloads
  and thread results support integers, strings, booleans, enums, structs, struct references
  and one-dimensional arrays of these types except enums. A channel can carry a reply
  channel of integers, strings or booleans, as in `chan chan bool`. Channel closing and
  `select` are unsupported. An array initializer such as `[]thread int{cap: n}` evaluates the
  capacity hint but still copies the array on append.
- A direct function or method call can omit a final by-value `@[params]` struct argument.
  Pass named fields directly, as in `os.mkdir(path, mode: 0o700)`. The compiler applies
  struct defaults, checks required fields and rejects duplicates. This shorthand supports
  the first 64 fields of structs without embedded records. Imported fields must be public.
- A final variadic parameter such as `dirs ...string` receives an array. Pass individual
  arguments, omit the tail or supply a single array with `...parts`. A `...voidptr` tail accepts
  pointers and can be forwarded as `[]voidptr`.
- Generic structs accept one or two explicit scalar arguments, such as `Box[int]` or
  `Pair[string, int]`. Fields can use a parameter directly, in an array (`[]T`), or in
  a map (`map[K]V`) with a supported key and value. Each combination has its own type and
  constructor. Imports can include unused methods on generic structs (including arithmetic
  and comparison operators), generic factories returning these structs, generic functions
  with inline callback parameters and two-parameter generic functions. The compiler checks
  their delimiters but cannot compile calls to those declarations yet.
- Single-parameter generic functions and methods accept explicit scalar type arguments,
  for example `first[int](values)`. Signatures can use `T`, `[]T` or `map[int]T` with an integer,
  boolean or string type. The map key can also be `string`, `u32` or `u64`.
  Functions can constrain the parameter to a named sum type, as in `[T Numeric]`
  or `[T strconv.Numeric]`. The compiler checks explicit and forwarded scalar arguments
  against the declared variants, including `f32` and `f64`.
  Calls inside a generic can forward `[T]`. Integer specializations support
  `T(n)`, `T{}` and `sizeof(T)`. Type inference and calls with `&T` are unsupported.
  In a specialization, `$if T is u64` tests the concrete scalar type. Forwarding a type
  argument preserves its name for `${T.name}` in strings, including `uint` and `u64`.
  Instances share the declaration's instruction space and count toward the declaration limit.
- Method-only interfaces such as `v.backend.Backend` accept structs and struct references
  with matching methods. Convert explicitly with `Backend(value)`, or supply the value
  where an interface is expected, including array elements, arguments, fields and returns.
  Dispatch uses a receiver and method addresses in declaration order. Each interface can
  declare up to 255 methods with zero or one result, including `!` and `?` returns.
  Named parameters can be mutable, as in `run(mut m ssa.Module, mut ctx PassContext)`.
  Implementations must match each parameter's mutability. Pass writable locals with `mut`.
  Methods after `mut:` require a writable local receiver and can be
  implemented by mutable or read-only methods. Methods marked `@[unsafe]` require an unsafe
  block. Interfaces can embed other interfaces before their methods, as in `io.ReadCloser`.
  Shared methods must have matching signatures. The 255-method limit includes inherited
  methods. Interface fields are unsupported.
- Named V functions as values, including callback parameters and struct fields.
  Named callback types such as `type Handler = fn (string) bool` work across modules. Callbacks
  accept immutable arguments and return zero or one value. Their signatures must match,
  including any `?` or `!` marker. Guards, propagation and `or` work as for direct calls.
  Check nullable callbacks against `unsafe { nil }` before calling them.
- `int`, `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `uint`, `u64`, `bool`, strings and
  Unicode `rune` values. String indexing and iteration use bytes. Use `s.bytes()` to copy the
  bytes into a new `[]u8` or `s.runes()` to decode UTF-8 into `[]rune`. Use `rs.string()` to
  encode a rune array and `r.str()` to encode a single rune.
  Integers support `n.str()` for decimal text, including in braced interpolation.
  Strings and runes support `.to_lower()` and `.to_upper()` using V's single-rune Unicode
  mappings. When needed, the GPU requests `vlib/builtin/rune_map.v` and
  `cmd/tools/vgpu/builtin/case.v` together. These files must be available under the bootstrap
  tool's V repository root or the standalone compiler's working directory.
  Strings also support `.to_lower_ascii()` and `.to_upper_ascii()`, including in braced
  interpolation. They change only ASCII letters and need no extra files.
  Invalid UTF-8 consumes one byte per replacement character. Encoding replaces invalid scalars
  and U+0000 with U+FFFD because strings are NUL-terminated.
  Escapes include `\n`, `\r`, `\t`, escaped quotes, backticks, dollar signs and backslashes.
  String literals also accept two-digit hexadecimal byte escapes such as `\x01`.
  The byte `\x00` is unsupported because strings are NUL-terminated.
  Raw strings such as `r'abc'` preserve newlines, backslashes and dollar signs literally.
  `@VEXEROOT` yields the directory used to resolve `vlib` at compile time. The bootstrap tool
  uses its V repository root. The standalone compiler uses its working directory.
  Append a literal suffix as in `@VEXEROOT + '/vlib/time/tzdata/zoneinfo.zip'`.
  `@VCURRENTHASH` gives the first seven characters of the Git commit at that root, or an
  empty string if unavailable. Use it directly or in a string such as `'V ${@VCURRENTHASH}'`.
  `$embed_file('text.txt').to_string()` embeds a text file in a constant or expression.
  Literal paths resolve from the declaring file's directory or start with `@VEXEROOT/`.
  File contents preserve dollar signs, backslashes and newlines. Embedded files count toward
  the 32 MiB input limit. NUL bytes, path interpolation and path escapes are unsupported.
  A string constant can join literal fragments with `+` across lines. The GPU emits one
  string for the whole constant, including when it appears in a braced interpolation.
  Braced interpolation accepts any supported expression whose value is a string, integer,
  boolean, rune or error, as in `${n + 1}`, `${names[i]}`, `${wrap([], names.len)}`,
  `${err.msg()}`, `${parse(text) or { 0 }}` and `${if ok { 'yes' } else { 'no' }}`. Strings nested
  in an expression can have interpolations of their own. Format specifiers such as `${n:04d}`,
  calls to generic functions, function literals and values of other types are unsupported.
  `'${module_name}/${name}'` combines the runtime parts in a single allocation. The scanner
  recognizes nested quotes and braces inside interpolation so skipped branches cannot hide
  later declarations.
  Decimal, octal and hexadecimal integers default to signed 64-bit `int` on Darwin arm64.
  Use underscores between digits in any of these bases, as in `1_000_000`, `0o7_55` or
  `0x7f80_0000`.
  Use a cast such as `i32(-2147483648)`, `u32(0o700)` or `u8(0xff)` for other widths or
  signedness. The types `i64`, `uint`, `u64` and legacy `isize` also use 64 bits.
  Byte, 16-bit and `i32` arithmetic wrap at the selected width.
  Mixed `int` and `i32` operations widen to `int`.
  Mixed `u32` and `u64` operations widen to `u64`.
  Arithmetic, bitwise `&`, `|`, `^` and `~`, comparisons, `!`, short-circuit `&&` and `||` work.
  Use `|=` for bit masks and `max_u64` for the largest unsigned 64-bit integer.
  Shifts `<<` and `>>` accept integer counts such as `u64(1)` and local expressions such as
  `mask << (id - first)` and `hash >> (64 - bits)`. Negative runtime counts and counts
  at least as large as the left operand's width yield zero. Signed right shifts extend the
  sign bit. Literal counts and same-module integer literal constants must be in range.
- `f32` and `f64` support casts, unary minus, `+`, `-`, `*`, `/` and comparisons.
  The GPU rounds decimal literals such as `0.5` and `1.25e-2` to the nearest binary value.
  The significand and any scaled numerator must fit in `u64`. The denominator can be
  a power of ten up to `10^36`, including for the rounding table in `strconv`.
  The compiler reports `unsupported floating-point literal` for malformed or larger values.
  Generated arm64 code performs the arithmetic. Native C calls can return floats.
  Calls with float arguments support up to eight total arguments and no variadic tail.
  Integer and floating-point arguments use separate register sequences.
  The compiler accepts `@[noalloc; nosuspend]` on math bindings. Darwin supplies
  `#flag -lm` through libSystem.
- Local declarations, assignment, integer updates, `if`/`else if`/`else` statements, and
  `if` expressions in assignments, returns and call arguments. Only the selected arm runs.
  They can chain `else if` arms in any of these places, and after `<<` as in
  `lines << if dry { 'keep' } else if old { 'drop' } else { 'wipe' }`. An append also takes a
  `match` value. In call arguments, an `is` condition does not narrow its variable.
  A local declaration such as `value := if ok { i++ args[i] } else { continue }` can use
  statements before the final value and chain `else if` arms. All arms that reach the
  assignment must produce the same type.
  Loops support conditions, integer ranges,
  and array or string iteration with an optional index, including `break` and `continue`.
  Use `for mut lock in locks.held { lock.release() }` to change the elements of a mutable
  local array or array field, with an optional index before `mut`. Each iteration reads the
  array again, so a loop sees elements that its body appends or an array that it assigns.
  An append moves the array, so change the element before appending to the same array.
  Use `for { ... }` for an endless loop. A function can end with one that has no `break`.
  Three-clause loops such as `for i := 0; i < args.len; i++ { ... }` declare a mutable
  `int` counter. The final clause can increment or decrement that counter with `++` or `--`.
- `defer { ... }` runs its block when the surrounding scope ends, including by `return`, `break`,
  `continue` or a failed call with `!` or `?`. Blocks run in reverse order, after the return value
  has been evaluated. `exit()` skips them. `defer(fn)`, `$res()` and a `defer` directly in an `if`
  arm that produces a value are not supported.
- On a `[]string`, `names.index(name)` returns the first matching position (starting at zero)
  or `-1` if there is no match. Use `rows[i] << item` to append one item to a dynamic array
  stored in a mutable array, and `locks.names << name` for a mutable array field of a mutable
  struct. Appending a matching array adds all its elements. The row index is bounds checked.
  Nested fields as in `a.b.items << item` are unsupported.
- Split a string with a string delimiter, as in `path.split('|')`. Matches do not overlap.
  Leading, adjacent and trailing delimiters preserve empty fields. An empty delimiter splits
  the input into individual UTF-8 runes and produces an empty array for an empty input.
  `line.split_nth(' ', 3)` returns at most three parts, and the last one keeps the rest of the
  input. A limit below one means no limit. `.split_n()` is the same method.
  Use `.split_into_lines()` for LF, CRLF or CR line endings. It keeps empty lines but adds
  no extra line after a final line ending. Empty input gives an empty array.
- Join a `[]string` with a string separator, as in `roots.join('|')`. Joining an empty array
  produces an empty string. Use `files.sort()` on a mutable `[]string` variable to sort it
  in place in ascending byte order.
- Array and string indices and slice bounds accept signed and unsigned integers.
  Bounds checks use the full index width and reject negative indices. For example, handle
  a missing element with `items[i] or { return false }` in a function returning `bool`.
- String comparisons, `.len`, `.starts_with()`, `.ends_with()`, indexing and slicing.
  String indices count UTF-8 bytes. Indexing and iteration yield `u8` values.
  Slices copy their bytes.
  Strings are NUL-terminated and cannot contain embedded NUL bytes.
  On a `[]u8` array, `.hex()` produces two lowercase hexadecimal digits per byte, including
  `00` for a zero byte.
  Use `.trim(cutset)`, `.trim_left()` or `.trim_right()` to strip any of the given characters,
  and `.trim_string_left(part)` or `.trim_string_right(part)` to strip one prefix or suffix.
  A cutset can contain multibyte characters if the string is valid UTF-8.
  Use `.trim_space()` to remove surrounding ASCII whitespace. Test a `u8` with `.is_space()`,
  `.is_letter()`, `.is_alnum()`, `.is_capital()`, `.is_digit()`, `.is_hex_digit()`,
  `.is_oct_digit()` or `.is_bin_digit()`. For strings, `.contains(part)` checks for a substring
  and `.index(part)` returns its first byte offset as `?int`. An empty substring matches at zero.
  `.last_index(part)` returns the last byte offset, and the string length for an empty substring.
  Use `.all_before()`, `.all_after()` or `.all_after_first()` for the first occurrence of a
  string delimiter, and `.all_before_last()` or `.all_after_last()` for the last occurrence.
  An empty or absent delimiter leaves the input unchanged.
  Convert a string with `.int()`, `.i8()`, `.i16()`, `.i32()`, `.i64()`, `.u8()`, `.u16()`,
  `.u32()` or `.u64()`. Conversions accept `0b`, `0o` and `0x` prefixes and underscores between
  digits, stop at the first invalid character and saturate at the limits of the type.
  Without leading digits the result is zero. Signed types also accept a leading `+` or `-`.
  Concatenate strings with `+`, or append to a mutable local or struct field with `+=`.
  The `.replace()` method accepts any two strings, as in `path.replace('@vroot', root)`, and
  replaces non-overlapping matches from left to right.
  An empty search string leaves the input unchanged. Use `.clone()` to copy a string.
  A constant initializer can append literal suffixes to a local or imported string constant,
  as in `shared_object_cache + '.shared'`. It can also replace bytes before appending
  literal suffixes, as in `os.wd_at_startup.replace('\\', '/') + '/'`.
- Array literals, indexing, slicing, `.len`, `.clone()`, append, nested arrays, and
  `in` and `!in` for arrays of strings, integers or enums.
  `.first()` and `.last()` return an element and stop the program if the array is empty.
  Edit a mutable dynamic array with `.insert(i, x)`, `.prepend(x)`, `.delete(i)`, `.pop()`,
  `.delete_last()` or `.clear()`. It can be a local or a struct field, as in
  `table.names.delete(0)`. To insert several elements, pass an array of the same type.
  An index out of range or an empty array stops the program.
  Like an append, each edit copies the array, so a struct copied earlier keeps its elements.
  `.reverse()` returns a reversed copy of a dynamic array.
  A spread such as `['run', ...flags, '-o', out, ...files]` copies the elements of a dynamic or
  fixed array into a new dynamic array. A literal can have spreads at any position, and every
  spread array and plain element must have the same element type.
  At the end of a block, `return []` uses the declared dynamic array return type.
  An empty `[]` takes its type from an assigned variable or field, as in `locks.held = []`.
  It also takes its type from a parameter, a struct field or the value that an `or`
  block replaces, as in `manifest.unknown['subdirs'] or { [] }`. In an `if` expression it needs
  a parameter, field or return type around the whole expression, not just a typed other arm.
  Array predicates such as `args.any(it == '-o')` and `names.all(it.len > 0)` evaluate the
  receiver once and the boolean expression once per element in order. The innermost predicate
  binds `it`. For an empty array, `.any()` returns false and `.all()` returns true.
  Use `names.filter(it.ends_with('.v'))` to keep matching elements in their original order.
  Filtering a dynamic or fixed array returns a new dynamic array, empty if nothing matches.
  Use `names.map(place(it))` to build a new dynamic array from the value of an expression for
  each element, including an `if` expression, a call with `!` or `or`, or a nested `.map()`. Pass
  an expression with `it` rather than a bare function name, as in `names.map(place)`.
  Pass a local dynamic array to a read-only parameter such as `chunks &[][]Item` with
  `process(chunks)` or `process(&chunks)`. A reference points to the array variable, so
  appending to the variable before reading the reference exposes the updated array.
  In `unsafe`, a worker can recover a reference with `&[][]Item(ptr)` from a `voidptr`
  taken with `voidptr(&chunks)`. Keep the variable alive until the worker has finished.
  Use `*chunks` to read the array. Direct indexing of a stored pointer requires `unsafe`.
  Internal `array` parameters in `builtin`, `os`, `strconv` and `sync` accept dynamic arrays of
  integers and booleans. They receive a packed copy with `.len`, `.element_size` and
  `.data` (in an `unsafe` block). Changes to the copy do not affect the source array.
  Maps accept `string`, `int`, `u32` or `u64` keys and support lookup, assignment, length,
  membership and deletion by key. `.keys()` returns an independent array in insertion order.
  Mutable dynamic arrays support bounds-checked element assignment, so the keys can be
  sorted in place. Values can be integers, booleans, strings, enums, structs
  or dynamic arrays of these types. A map can also store channels of integers, booleans
  or strings, as in `map[u64]chan bool`. Read-only map arguments accept `&map[K]V`.
  Single-level maps with these four key types can store arrays of struct references, as in
  `map[u64][]&Entry`. Outside `unsafe`, use an `if` guard or an `or` fallback for these lookups.
  A struct field can store a read-only map reference with an `unsafe { nil }` default.
  Check it with `isnil(g.used_fns)` before indexing through `(*g.used_fns)[name]`.
  Use `[]&map[string]bool{}` to collect read-only references to several maps. Inside
  `unsafe`, `&t.used_fns` borrows the current map allocation from a mutable field.
  Updating entries is visible through the reference. Replacing the field leaves existing
  references pointing to the previous allocation.
  A single-level map with integer, boolean, string or `[]int` values can use an integer alias
  as its key, as in `map[flat.NodeId]string`. The key and value can use the same integer
  alias or different ones, as in `map[flat.NodeId]ValueID`. Lookup and iteration preserve
  each alias for method calls. Integer alias keys also accept enum and struct values,
  as in `map[TypeId]AllocationLayout` and `map[flat.NodeId]PreflightOptionLayer`.
  Use `g.entries.delete(id)` to remove a key from a mutable map field.
  Use `.clear()` to remove all entries from a mutable local map or map field.
  A map's `.clone()` copies the entries in insertion order. Nested arrays and maps still
  share storage. Use `for _, mut values in result { values = values.clone() }` on a
  mutable local map to copy each array as well. The key remains read-only.
  Maps with `string`, `int`, `u32` or `u64` keys can hold arrays of maps with those key types
  and integer, boolean or string values or arrays of these, as in
  `map[string][]map[string][]string`.
  These four key types also support two-dimensional arrays of integers, booleans or
  strings as values, as in `map[u32][][]u32`.
  An `i32` key can index integer, boolean and string values or an inner map with these
  values and one of the four keys above, as in `map[i32]map[string]string`.
  An `i64` key can index integers, booleans, strings, structs and references to structs,
  as in `map[i64]FastcTypeMemoEntry` and `map[i64]&RuntimeDirectoryStream`.
  Values can also be arrays of integers, booleans or strings, as in `map[i64][]u8`.
  Lookups use all 64 bits of the signed key.
  Two-level maps also accept the four original key types at each level, as in `map[u32]map[u32]int`
  or `map[string]map[u64]string`. A write like `ids[outer][inner] = value` creates a missing
  inner map before evaluating the inner key. Reads leave the outer map unchanged.
  For nested maps of struct references, such as `map[string]map[string]&Field`, assign a
  complete inner map. Use an `if` guard or an `or` fallback at each lookup outside `unsafe`.
  Missing keys yield the struct defaults or an empty
  collection for struct or collection values. A fallback
  such as `counts[key] or { 42 }` runs only when the key is absent.
  Use a guard like `if item := items[key] { ... }` or an `or` block when looking up a sum
  value, a reference to a sum or a reference to a struct. The guard checks key presence
  even when the stored value is zero. A loop like `for key, value in items { ... }` visits
  entries in insertion order. Updating an existing key preserves its position.
- Literal constants and arithmetic on numeric constants, including forward references
  and imported constants. Integer constants can use `sizeof(int)` and other supported
  scalar sizes. A shift count can be a literal, a same-module integer literal constant
  or a numeric cast of a local enum member, as in `u64(1) << u8(NodeKind.struct_init)`.
  Constant arrays accept integer expressions starting with a literal or local integer
  constant, `f64`, rune or string literals and local or imported string constants.
  A newline can separate elements starting with an integer or name, as in the UTF-8
  property table. Add `!` after the closing bracket for fixed literal arrays.
  The driver sets no user defines. A call like `$d('limit', 200)` uses its integer literal
  default in constants and other expressions, including casts and arithmetic.
  Fixed arrays of rune literals use integer elements. An initial numeric cast sets the element
  type, as in `[u8(65), 66]!` for bytes or `[f64(0.5), 0.05]!` for doubles.
  Dynamic literal arrays can also start with a numeric cast such as `f64(1e+00)`.
  Fixed arrays of struct literals accept comma-separated entries of the same type.
  A constant array starting with a struct literal, function call, enum member or
  imported constant takes its element type from the first value and runs once during startup.
  A string literal can initialize a byte array, as in `const digits = '0123456789'.bytes()`.
  Constant maps accept either string literals or nonnegative integer literals as keys.
  Each map has one key type and values of one kind
  (strings, nonnegative integers, booleans, members of one enum or nonempty arrays of strings).
  The entry point builds these maps and
  references such as `const settings = &Settings{}` once.
  A constant may call a local or imported function returning one ordinary value.
  Arguments can be string literals, array literals or calls with no arguments, as in
  `make_key('builtin', 'map.set')`, `mask([flat.id_a, flat.id_b])` or `name_set(util.names())`.
  Calls also accept an integer literal or a local or imported constant as the sole argument.
  A call with multiple arguments can start with a named constant and use a shorthand
  enum value, as in `build_fixed_huff_tree(fixed_litlen_lens, .litlen)`.
  A string result can be compared with a string literal using `==` or `!=`.
  The generated entry point evaluates these calls once before `main`, ordering dependencies
  through direct calls. The dependency check includes calls in conditional branches.
  Indirect calls are checked at runtime.
  String aliases such as `type BFact = string` retain their identity in method calls and
  sum types. Construct a variant with `BFact('darwin')` and convert it back with `string(fact)`.
  Integer aliases such as `type Duration = i64` support methods. The compiler uses the
  declared alias for method lookup and the underlying integer width for arithmetic.
  Pointers to integer aliases retain their declared type across modules. Pass a mutable
  local's address directly to a call. Inside `unsafe`, cast a `voidptr` to an alias pointer,
  dereference it or index it for reads and writes. Raw pointer indexing uses the underlying
  integer width and has no bounds check. Use `sizeof(NodeId)` for a local integer alias.
  Named byte arrays such as `type Builder = []u8` support conversion from `[]u8`,
  array operations and methods, including mutable receivers. References such as
  `&strings.Builder` retain the named type and can be stored in struct fields.
  Keep the referenced array variable alive for as long as the reference is used.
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
  Combine members of the same flag enum with `|`, as in `props: .integer | .unsigned`.
  The builtin `ChanState` enum supports `.success`, `.not_ready` and `.closed`, including
  comparisons, field defaults and exhaustive matches.
- Sum types with up to 32 distinct variants support integers, floats, booleans, strings,
  enums, structs and arrays. The integer variants `int`, `isize`, `i64`, `uint` and `u64`
  have distinct tags even when their storage widths match.
  Wrap values explicitly with `Value(item)` or pass a variant where a
  sum is expected in an argument, return, assignment or field. Each box contains a tag
  and one payload slot. An immutable `&Value` borrows the box.
  Test a variant with `is` or `!is`. A failed `as` cast traps at runtime.
  For an immutable local, `if x is Leaf && x.value > 0` narrows `x` in the right operand
  and the true branch.
- A `match` statement or single-expression arms in a value-producing `match` evaluate the
  subject once. Use variant types for sums and `.member` for enums of up to 256 members.
  Separate alternatives with commas. Cover every case or finish with `else`. A single
  variant arm narrows an immutable local to its payload for the duration of that arm.
  String subjects accept non-interpolated string literals, including comma-separated
  alternatives. Use a final `else` arm. Duplicate labels are rejected after decoding escapes.
- Files marked `@[has_globals]` can declare storage such as `__global words = [16]u64{}`.
  They can also initialize globals with a zero-argument function call.
  Typed declarations such as `__global count int` and `__global path [4096]u8` start at
  zero. Typed pointer globals such as `__global flags &u64` start at nil.
  A typed struct global uses the struct's field defaults. Typed dynamic arrays can use
  a matching empty literal, such as `__global ids []u32 = []u32{}`. Assign integers, booleans,
  structs, struct references, dynamic arrays and callbacks directly, and write individual
  fixed array elements with bounds checks. Globals initialized with integer, boolean or string
  literals, such as `__global width = 64` or `__global spelling = 'i64'`, also allow reassignment.
  Globals initialized with a call or a fixed array literal stay read-only.
  Spawned workers inherit the entry thread’s storage.
  The entry point initializes storage before running each module's `fn init()` once,
  with imported modules first. Globals, call-initialized constants and module initializers
  share a limit of 2048 startup slots. A constant initialized with a local struct literal
  uses one slot. It can supply named fields, as in `const small = Primitive{size: 8}`, or
  use the defaults, as in `const empty_node_value = Node{}`. The struct can be declared
  later in the module. Another constant can refer to that struct value by name.
  A second constant such as `const empty_node_ptr = &empty_node_value`
  can reference that storage without another slot. A field of type `&Node` can use the
  pointer constant as its default in the same module. A constant initialized directly with
  `&Node{}` creates one shared instance and uses one startup slot.
  A struct constant can borrow a named sum constant in the same module, including one
  declared later. Fields initialized with `&builtin_u8_type` share that constant's box.
  For Darwin mutexes, mark `__global lock C.pthread_mutex_t = C.PTHREAD_MUTEX_INITIALIZER`
  with `@[cinit]`. The generated startup code allocates the storage once and calls
  `pthread_mutex_init` with default attributes before module initialization.
  Borrow `&lock` for C calls taking `voidptr` or `&C.pthread_mutex_t`. Mutexes cannot be copied.
- The Darwin worker bindings in `v.workers` use an opaque `C.pthread_t` handle and
  `C.v_pthread_create_with_stack`. Link the prebuilt `vlib/v/pthread_helper.o` object.
  Pass a mutable handle by address, a `uint` stack size, a `fn (voidptr) voidptr`
  callback and its argument. The callback shares V startup storage. Keep the argument
  alive until `C.pthread_join` completes.
- Darwin struct fields of type `C.pthread_mutex_t`, `C.pthread_rwlock_t`, `C.pthread_cond_t`,
  `C.pthread_rwlockattr_t` and `C.pthread_condattr_t` have separate opaque storage. Pass a field
  address such as `&m.mutex` directly to a C function taking `voidptr` or the matching typed
  pointer. Initialize and destroy each object through pthreads. Direct field reads and writes
  are unsupported. The `@[trusted]` attribute on C declarations preserves argument checks.
- Fixed arrays of `int`, `i8`, `i32`, `u8`, `u16`, `u32`, `u64`, `f64`, `bool`, `string`,
  `voidptr` and `thread` accept decimal lengths from 1 to 131072. A length may also name a
  local or exported imported constant, as in `[sha256.size]u8`. Define the constant with
  a decimal literal or a left shift such as `const shard_count = 1 << shard_bits`. The shift
  count can be a literal or a literal constant in the defining module. Either constant can
  appear later, even in a different file.
  Mutable locals and arguments support checked element assignments. A local integer alias
  such as `type Cc = u8` uses its underlying element type in a fixed array.
  String elements start empty.
  Use `unsafe { [4096]voidptr{} }` for null pointers.
  Use `[3]int{}` to zero-initialize an array or `[-1, -1, -1]!` for a literal of up to
  4095 elements. Slicing produces a dynamic array.
  Two-dimensional fixed arrays of the listed numbers, booleans and strings support up to
  32 rows and 64 columns. Use `[16][8]u64{}` for zeroes or
  `[16][8]u64{init: [8]u64{init: ~u64(0)}}` for all ones. The initializer runs once per element.
  Each row has separate storage. Assign individual elements with `a[row][column] = value`.
  Both indices are bounds checked. Whole-row assignment is unsupported.
  For fixed `u64` arrays, `unsafe { voidptr(&words[0]) }` passes a bounds-checked element
  address to native code. Fixed `i32` arrays use four bytes per element, so a mutable
  `[2]i32{}` can receive two descriptors from `C.pipe(&fds[0])`.
- Fixed arrays of sum types support lengths from 1 to 4096. Each slot in a struct field
  such as `values [4096]types.Type` starts without an active variant. Initialize a local array
  with an expression such as `[2]types.Type{init: types.Type(types.Void{})}` outside `unsafe`.
  Indexed writes to mutable fixed array fields check bounds.
- Fixed arrays of dynamic arrays of structs or sum types support 1 to 1024 rows, as in
  `params [128][]types.Type`. Each row starts empty. Assign a whole row with
  `cache.params[slot] = params` and read elements with `cache.params[slot][i]`.
- Fixed arrays of references to sum types or structs support lengths from 1 to 4096.
  A field such as `values [512]&Type` starts with nil slots. Initialize local arrays
  with an expression such as `[2]&Type{init: &value}` or use `unsafe { [2]&Type{} }`
  for nil slots. Check for nil before using an unfilled slot.
- Fixed arrays of structs support lengths from 1 to 4096.
  Each slot holds a separately constructed record. A struct marked `@[aligned: 64]`
  starts on a 64-byte boundary, including when used as an array element. Alignment
  must be a power of two from 1 to 4096. Use `unsafe { &slots[i] }` to obtain the
  address of an element. Pass a direct `u64` field address such as `&counter.slots[i].value`
  to a function taking `&u64`. Element storage is noncontiguous.
- A `union` can contain integer, boolean, rune, floating-point and `voidptr` fields.
  It can also contain fixed `u8` arrays of one to eight bytes, as in `encoding.binary`.
  Members overlap in one zeroed eight-byte slot. Array elements occupy consecutive bytes
  in Darwin arm64 little-endian order. A literal can set one member.
  Writing a narrower member preserves the other bytes. Use `unsafe` to read union fields.
- Structs with named field initialization, field access, assignment to `mut:` fields
  on mutable locals or arguments, and integer, rune, string, boolean or nil defaults.
  For structs without embedded fields, a positional literal such as `Point{1, 2}` must
  supply every field in declaration order. Do not mix named and positional fields.
  A direct alias of a local or imported struct, such as
  `type FastcCodesignShim = machosign.CodesignShim`, shares the struct's fields and defaults.
  Use explicit conversions in either direction. Each type can define its own methods.
  Integer fields can use a rune literal cast to their declared type as the default.
  `int` and `u8` fields also accept rune literals directly. A `u8` default must fit in one byte.
  Dynamic array fields accept nonempty array literals such as `line_offsets []i32 = [i32(0)]`.
  Each instance gets its own array.
  Mutable integer fields accept `+=`, `-=`, `++` and `--`. Unsigned ones also accept `&=` to
  clear bits using a mask.
  Structs support up to 4096 fields. Only the first 64 can be marked `@[required]`.
  Struct literals must supply each required field. In a `.c.v` file,
  record and sum type references, typed pointers and `voidptr` fields can default to `nil`.
  In other files use `unsafe { nil }`. V fields can store `&string` and `&voidptr` as distinct
  pointer types. A sum type field can default to a constant of the same type declared in
  the same module, including a conversion such as `const empty = types.Type(types.void_)`.
  A sum type field can also default to a variant literal such as `VoidValue{}` or an
  explicit conversion such as `Type(Void{})` or `Type(void_)`.
  A reference field such as `return_type &types.Type = types.empty_type` can use an exported
  constant that takes the address of a named sum conversion. References to the same constant
  share a single startup slot for its value.
  Integer fields accept local or imported constants of the same type as defaults,
  including aliases such as `expected_expr_node flat.NodeId = flat.empty_node`.
  An integer alias field can also use a literal converted to that alias, as in
  `lhs_id flat.NodeId = flat.NodeId(-1)`.
  Floating-point fields accept decimal literals, including negative values. Callback fields
  accept local or imported functions with matching signatures as defaults.
  Field defaults may call a zero-argument function in the same or an imported module.
  A reference default such as `memo &Memo = &Memo{}` allocates a new record per instance.
  An `int` default can also multiply integer literals.
  A struct may embed one leading local struct. Its fields support initialization and read
  access through the outer struct. Use the embedded name to call its methods, for example
  `info.FileMode.bitmask()`.
  A leading reference alias such as `type UnknownDataRef = &UnknownData` can be embedded
  with a named constant default initialized by `&UnknownData{}`. Empty literals share that
  reference. Initializing promoted fields such as `Unknown{reason: 'missing'}` creates a
  fresh payload. Supplying `UnknownDataRef: p` preserves `p` and excludes promoted fields.
  Methods accept value, read-only reference and mutable receivers.
  A `mut` struct parameter accepts a mutable struct local or a mutable `&Struct` local, as in
  `mut helper := new_process()` followed by `wait(mut helper)`.
  To call a mutable method on a struct value, declare the variable with `mut`. With a
  reference such as `p := &Item{}`, calling `p.reset()` updates the shared record even if
  the binding is immutable. Other references see the changes, while a value copied with
  `saved := *p` keeps its previous fields. A struct marked `@[noinit]` can only be constructed
  in its defining module.
  Use `&Type{...}` to create a record reference. Dynamic arrays such as
  `[]&module_name.Item` can store these references. Use `[]voidptr` for opaque pointers.
  Structs can carry `@[heap]`.
- Inside `unsafe`, a struct reference allows direct assignment to mutable `&T` and
  `voidptr` fields. Take the address of a mutable `&T` field with `&node.next` to
  obtain a `&&T` for a struct `T`. Read or replace the stored reference with `*link`
  or `*link = node`. Use `&(*link).next` to advance along a list. These links can
  round-trip through `voidptr(link)` and `&&T(ptr)`.
- An `IError` field can default to `none`. Test it with `is none` or `!is none`.
  The empty error returns an empty message and code zero.
- A `C.atomic_uintptr_t` struct field starts at zero. Use the declarations of
  `C.atomic_load_ptr` and `C.atomic_store_ptr` from `sync.stdatomic` and pass
  `&voidptr(&ch.field)` as the first argument, where `ch` is a struct reference.
  The compiler emits ARM64 `ldar` and `stlr` instructions. Stores require a mutable field.
  Plain field access and compare-and-exchange operations are unsupported.
- Calls to functions and methods marked `@[unsafe]` require an explicit `unsafe` block.
  The block can contain statements or a single expression. Bounds checks remain active,
  including in functions marked `@[direct_array_access]`. The `@[ignore_overflow]` attribute
  leaves wrapping integer arithmetic unchanged.
- In files with a module declaration, `$if` and `$else` can select imports and declarations.
  They also select constant initializers, statements and single expressions.
  The target is `macos` and `arm64`. The predicates `windows`, `linux`, `ios`, `solaris`, `amd64`,
  `i386`, `prod`, `test`, `native`, `js`, `wasm`, `prealloc`, `freestanding`, `syscalls` and
  optional defines are false. The same applies to `tinyc` and `freebsd`.
  Conditions can use parentheses, `!`, `&&` and `||`. An attribute such as
  `@[if race ? || vrace ?]` can combine optional defines with `||` or `&&`.
  The compiler checks the arguments of disabled calls and omits their evaluation.
  These attributes support functions with immutable arguments and immutable methods
  without explicit arguments. Both must have no return value.
  The compiler accepts `no_profile` and `no_trace` and emits no profiling or tracing hooks.
- Call non-generic static methods on structs and enums, as in `Time.new(t)`,
  `time.Time.new(t)` or `Token.from_string_tinyv(name)`.
  Static methods have a separate scope from module functions and instance methods.
- Struct values with a declared equality method like `fn (a Pair) == (b Pair) bool`
  use it for both `==` and `!=`. Sum types also support a declared equality method.
  Without one, nonempty flat structs of integers, enums, booleans and strings compare by
  field value, including after dereferencing a struct reference.
  A declared `<` method on a struct supplies all four ordering comparisons.
  Structs can define binary `+`, `-`, `*`, `/` and `%` methods with two operands and a result
  of the same struct type. A binary `-` method can also return an integer or integer alias
  such as `time.Duration`.
  The compiler accepts `@[deprecated_after: '...']` and `@[json: '...']` metadata without
  emitting deprecation warnings or generating serialization code.
- Optional integers (`?int`, `?i64`, `?u32`, `?u64`), strings, enums and sums such as `?types.Type`
  support guards, comparison to `none` and `or` fallbacks.
  A present zero or empty string passes the guard. Unwrapping an optional integer alias
  such as `?ValueID` preserves the alias and its methods. Optional arrays of scalars, enums,
  structs or sum types, like `?[]types.Type`, distinguish a present empty array from `none`.
- Options and results with `none`, `error(message)`, `error_with_code(message, code)`
  and matching propagation. Built-in `IError` values provide `.msg()` and `.code()`.
  A `return` can pass on the result of a call that has the same `!` or `?` marker, with a value,
  several values or none, as in `return dir.open(name)`. Inside the returned value this also works
  at the end of an `or` or `unsafe` block and in the arms of an `if` or `match` with a value.
  `return text.index(part)` works the same way in a function that returns `?int`.
  An arm of a returned `if` or `match` can be `none` in a function with a `?` result or an
  error with a `!` result, as in `return if path != '' { path } else { none }`.
  A struct with a leading embedded `Error` can be returned as an `IError` or as a failure.
  Its public `.msg()` and `.code()` methods override the empty message and zero code.
  `err.str()`, `${err}`, `println(err)` and `eprintln(err)` give the message, followed by
  `; code: N` when the code is positive. An `IError` field set to `none` gives `none`.
  Single values, array indexing and string indexing accept `or` blocks. A block can start with
  `println` or `eprintln` calls, then supply a replacement expression, return from the enclosing
  function or call `exit(code)`. A discarded result needs no replacement value.
  A block can also call functions and methods that return no value. For example,
  `save() or { remove(tmp) or {} return err }` discards the cleanup error and returns the
  original error. A nested `or` block has its own `err` while handling a failed result.
  For a call returning `!` or `?` without a value, the block can end in a guarded return
  such as `save() or { if strict { return err } }`. If the condition is false, execution
  resumes after the call unless the block has a final unconditional return, as in
  `save() or { if strict { return err } return }`.
  Inside a loop, a block can end with `break` or `continue`, as in
  `end := rest.index(',') or { break }`. It applies to the innermost loop. In the sequence of
  a `for` statement, it applies to the surrounding loop. Loop conditions and array predicates
  do not accept these exits.
  When the call is a whole statement or the whole right side of `:=` or `=` to a local, the block
  accepts any statement, as in `lines = read() or { n++ if n < 9 { continue } return err }`.
  If the result is used, the block must end with a value, `return`, `break`, `continue` or `exit`.
  If it is not, the block can still end with a value of the same type, as in
  `store.put(n) or { failed << err.msg() true }`, or without one.
  In other positions, such as call arguments and `return f() or { ... }`, only the forms above work.
  Only the failure path runs the block. Result fallbacks can inspect `err`, for example
  `read() or { eprintln(err.msg()) return err }` in a function returning a result.
  Use `if value := call() { ... }` to bind an option or result on success.
  The `else` arm of a result guard can inspect `err`. Optional error and struct fields
  and locals support `?IError(none)` or `?Item(none)`, comparison with `none`, guards
  and `or` fallbacks.
- `println` writes to standard output and `eprintln` to standard error. Both accept integers,
  floats, booleans, strings and errors. Float formatting uses Darwin's printf family and can differ
  from the standard compiler in precision and exponent notation. `exit(code)` terminates
  the program with an `int` status code.
- Simple imports such as `import lib.maths` with calls to public functions like
  `maths.product()`. The host looks under the program directory, then `vlib` (relative to
  the working directory for the standalone compiler). Imported files must declare the
  module named by the final path component. An alias such as `import lib.maths as numbers`
  changes the qualifier in that file to `numbers` and preserves the module identity.
  A selective import such as `import lib.maths { product, Entry }` also makes those public
  functions and types available without a qualifier in the importing file. Constants still
  need a module qualifier. The compiler checks unused selections for visibility and duplicates.
- A directive such as `#flag darwin @VEXEROOT/vlib/os/execute_capture_nix.o` adds a prebuilt
  object to the link. A path ending in `.a` selects a prebuilt static archive such as
  FastC's Darwin `libtcc.a`. A direct `#flag @VEXEROOT/vlib/sync/thread_helper.o` applies on
  all targets. The device selects `darwin` and `macos` flags and returns path spans alongside
  the Mach-O object. The bootstrap resolves paths under the V source root. The standalone
  compiler uses the current directory, as for `vlib`. Raw `.o` output omits these dependencies.
  Direct `#flag @VMODROOT/...` dependencies accept `.o`, `.a` and `.c` paths. A C source path
  selects the adjacent prebuilt object, e.g. `run_signals_nix.c` selects `run_signals_nix.o`.
  A quoted `#insert "@VEXEROOT/path/name.h"` requires `path/name.o` to export the functions
  declared in V, except for the native cache binding below. The device only reads the path.
  The Unix stdatomic and Darwin TCC include paths have no effect on prebuilt inputs.
  The Darwin constants `C.memory_order_relaxed`, `C.memory_order_acquire` and
  `C.memory_order_release` are available as `i32` values.
  Linking requires the objects and archives to exist. The compiler does not build C sources.
- A comparison can mix an `int` with a `u32` or a narrower integer, as in
  `u32(information.st_uid) != os.getuid()`. A negative literal cannot be compared with an
  unsigned value. Masking an unsigned 8-bit or 16-bit value with a C constant gives an `int`.
- Explicit `fn C.name(...)` declarations accept named or unnamed parameters.
  C calls support up to 16 arguments including an optional `...int` or `...voidptr` tail.
  Darwin arm64 passes the first eight fixed arguments in registers. Additional fixed arguments
  use naturally aligned stack slots. Variadic arguments use eight-byte stack slots.
  Arguments and results may be integers, booleans or opaque pointers (`&C.Name`, `voidptr`,
  `&int`, `&i32`, `&u32`, `&u8`, `&u16`, `&&u16`, `&u64`, `&i64`, `&char`, `&voidptr`).
  Native functions returning `int` or `i32` use the 32-bit C ABI. Use `i64` for signed 64-bit
  native results.
  Pass C literals such as `c'abc'` to `&char` parameters.
  `&char(s.str)` borrows a V string's bytes. In an `unsafe` block,
  `cstring_to_vstring(ptr)` copies a non-null C string into new storage.
  Append C string pointers to `[]&char{}` and terminate the vector with `&char(unsafe { nil })`.
  Its `.data` supplies a native `&&char` argument.
  V declarations of `struct C.Name` may have `@[typedef]`, scalar or pointer fields, named
  callback fields and fixed arrays of integers or `char`. The compiler accepts `<dirent.h>`
  and `<sys/uio.h>` with explicit V declarations such as `C.writev` and `&C.iovec`.
  It also accepts `<CommonCrypto/CommonDigest.h>` with a V declaration for `C.CC_SHA256`.
  In an `unsafe` block, `&u8(ptr)` converts a `voidptr` to a byte pointer and `p + n`
  advances a byte pointer by an `int` offset.
  The runtime's empty `@[typedef]` declarations for `C.host_t` and `C.task_t` represent
  32-bit unsigned Mach port names. Other C records outside the Darwin time layouts below
  remain opaque and support only pointers.
  The target skips the Linux-only `<sys/timerfd.h>` include and accepts the time module's
  LegacySupport include path without opening any headers.
  The caller must declare the correct ABI. The target defines the Darwin error numbers
  `C.EPERM`, `C.ENOENT`, `C.EACCES`, `C.EEXIST` and `C.ENOTDIR`, plus the `C.FIONREAD`
  request for `C.ioctl`. A C call can borrow a mutable local `int` as a `voidptr` using `&n`.
  It also defines `C.STDIN_FILENO`, `C.STDOUT_FILENO` and `C.STDERR_FILENO`.
  Repeated declarations share a symbol when their signatures agree. In C declarations,
  `charptr` is equivalent to `&char`, and by-value `int` and `i32` use the same signed
  32-bit slot. If both result spellings occur, the shared declaration uses `i32`.
  Pointer parameters such as `&int` and `&i32` remain distinct. If one compatible declaration
  includes `@[noreturn]`, the shared declaration retains it.
  The target recognizes the diagnostics server's `<errno.h>`, `<signal.h>`, `<sys/file.h>`,
  `<sys/wait.h>` and `<unistd.h>` directives without reading the headers.
  It also accepts the Darwin random source's `<sys/random.h>` directive.
  The evaluator can use `<stdio.h>` with Darwin's `C.SEEK_SET`, `C.SEEK_CUR` and `C.SEEK_END`.
  Darwin's values for the `C.O_*` flags, `C.AT_FDCWD`, `C.AT_REMOVEDIR`, `C.S_IFMT`, the
  common file types, owner permissions and job-control signals are also available.
  Its file operations also recognize `C.EBADF`, `C.EIO`, `C.EAGAIN` and `C.ENOMEM`.
- Darwin's `C.proc_pid_rusage` can write to a mutable local of the `V3RusageInfo` type in
  `v.bench`. Use a literal or a same-module integer constant for flavor 0 or 4. The native
  output starts with a 16-byte UUID followed by up to 35 unsigned 64-bit counters.
  A successful call replaces the local and preserves counters beyond the requested prefix.
  A failed call leaves the local unchanged.
- Borrow a mutable `int` or `i32` local for a matching output parameter with `&n`.
  The pointer must stay within the lifetime of the local. The Darwin `os.wait4` wrapper
  uses an `if` expression to select a local `&i32` or a typed nil pointer. In an `unsafe`
  block, `*status = value` writes the pointee's declared width and `&C.rusage(ptr)`
  converts a `voidptr` to a named C pointer.
- The Darwin `term.termios` wrappers can pass `&C.termios(state)` as the last argument to
  `C.tcgetattr` and `C.tcsetattr` in an `unsafe` block. The compiler checks the V `Termios`
  fields and converts the 20 control characters between V array slots and inline Darwin bytes.
  A successful read replaces the mutable local. A failed read leaves it unchanged.
  The target defines `C.TCSANOW`, `C.ECHO` and `C.ICANON`.
- Darwin `C.timespec{}` and `C.timespec{seconds, nanoseconds}` locals occupy two adjacent
  64-bit slots. Read `.tv_sec` and `.tv_nsec`, assign a new value, or pass the address to
  `C.nanosleep`. The target recognizes `<time.h>`, `C.EINTR` and `type C.time_t = i64`.
  A literal zero can supply a null pointer for a named C pointer argument as in `C.time(0)`.
  Mutable timespec fields support assignment, `+=`, `-=`, `++` and `--`.
- The Darwin target also knows the layouts of `C.tm`, `C.timeval` and
  `C.mach_timebase_info_data_t`. Their V declarations must match the field names, order and
  widths in `vlib/time`. Named initializers zero omitted fields. V functions can pass and return
  these records and `C.timespec` by value. C functions take pointers to the records.
  `C.stat{}` works the same way with the field names in `vlib/os`, for `C.stat`, `C.lstat` and
  `C.fstat`. Its fields are read-only.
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
  `or {}`. Other C macro definitions remain unsupported.
- For the driver's `native_object_cache.h` insert and matching V declaration of
  `C.v_native_object_cache_publish`, the GPU emits a Darwin `link` call. Publication returns
  zero on success and the system error number on failure, preserving an existing destination.
- The GPU emits a zero-timeout Darwin `poll` call for the `@DIR/fd_poll.h` directive with
  `C.v_os_fd_poll_revents` and for `@VMODROOT/vlib/v/cmdexec/cmdexec_poll.h` with
  `C.v_cmdexec_poll_revents`. The cmdexec binding also accepts the evaluator's `@VEXEROOT`
  prefix. Both spellings keep the separate `cmdexec_wait.o` link dependency.
  The target defines `C.POLLIN`, `C.POLLERR`,
  `C.POLLHUP`, `C.POLLNVAL`, `C.LOCK_EX` and `C.LOCK_NB`.
  Darwin open flags include `C.O_CREAT`, `C.O_RDONLY`, `C.O_WRONLY`, `C.O_RDWR`, `C.O_EXCL`,
  `C.O_NOCTTY`, `C.O_TRUNC`, `C.O_APPEND`, `C.O_NONBLOCK` and `C.O_SYNC`.
  The compiler never opens or preprocesses C headers.

For the file lock helper, build the adapter from the repository root before linking.

```sh
xcrun clang -arch arm64 -mmacosx-version-min=11.0 -I. -c cmd/tools/vgpu/standalone/filelock.c \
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

## More of the language

These additions take precedence over the limits named above.

- `match` on integers, runes, booleans and any other values of strings and enums, with expressions
  and inclusive ranges as patterns. A `match` statement on them needs no `else`.
- `match` and `if` with any statements in their arms as values everywhere: arguments, struct
  fields, operands, conditions, results.
- Each arm of `return match` and `return if` returns like a separate `return`, including `none`
  and errors.
- A function whose `if` and `else` arms all return needs no `return` at the end.
- A call that returns `?T` compares with `none` and can initialize a variable, field or parameter
  of type `?T`.
- `or` blocks and `unsafe` blocks with any statements before their value, at any position of an
  expression.
- `is`, `!is` and `match` smart cast variables and field paths such as `w.a`, mutable ones too, in
  `&&` and `||` chains, groups, `if` values, `else` blocks and after `if x !is T { return }`. An
  assignment ends the smart cast.
- Fields that all variants of a sum type share, also in an arm for several variants.
- `==` and `!=` on structs with any fields, embedded structs, nested arrays, fixed arrays and sum
  types, and `in` for arrays of these. A `==` method is used where the type has one.
- `return x` for a variable of type `?T`, and `int(flag)` for a bool.
- `a, b := if c { f() } else { 1, 'x' }`, the same with `match`, and `a, b := unsafe { f() }`.
- A reference to a sum type converts to the sum in arguments, fields, elements and assignments,
  and an argument of a sum type to a reference.
- `err is E` and `err !is E` for a struct that embeds `Error` or has the methods `msg` and `code`,
  with the smart cast of `err`. `msg` and `code` do not have to be public.
- `x != none` and `x == none` cast an option to its payload in the code that runs only when it has
  one, for variables and field paths, like a smart cast of a sum type.
- Arms of a value `if` or `match` can mix an option with `none`, and an integer with an alias of
  it.
- Elements of an array of a sum type convert to the sum: `[Type(a), b]`, and `[a, b]` where the
  context is `[]Type`.
- Arms of a value `if` or `match` can hold different functions of one signature. A mutable
  variable declared with `unsafe { nil }` is a `voidptr`.
- `a << b` appends one element if the array `b` is a variant of the sum type of the elements and
  is a literal or a variable, as in V.
- `==` and `!=` of two references compare the structs, as V does, unless an operand is a parameter
  with a reference or `&` of a variable. A `==` method is used where the type has one.
- `==` and `!=` compare maps, and structs, arrays and sum types that contain maps, options or
  themselves.
- An immutable bool keeps the smart casts of the tests that it is declared with: `both := a is T
  && b is T`.
- Arms of an `if` can mix a sum type and its variants, `else if` arms can have sums and options,
  and `&x` of a sum variable works for arguments, arms and struct variants.
- A rune is an unsigned 32-bit number. An operation of a character literal with a small integer is
  a C int until it is stored, as in V: `s[0] - \`0\` < 0`.
- Constant arrays of bools and of named numbers, `x == []`; a `select` with `else` skips a closed
  channel.
- Calls of generic functions in the default value of a field.
- A struct argument fits a `&Struct` parameter and a struct reference fits a `Struct` parameter,
  as in `child(node, 0)`. References to variables, fields and elements (`&x`, `&x.f`,
  `&x.items[i].f`) see later changes to them.
- `mut` arguments accept fields and elements, such as `f(mut g.cache)` and `f(mut
  items[i].names)`.
- `*p` reads the value of a pointer to an integer, string, `voidptr` or C string.
- A struct reference fills a variable, field, element or map value of its struct type with a copy,
  and compares with a struct.
- `&T(x)`, `&Sum(x)` and `voidptr(x)` convert between pointers and references. In `unsafe`, `p +
  n`, `p[i]` and `&p[i]` work for pointers to integers, booleans, floats, strings and structs.
- A `voidptr` parameter takes any pointer, a literal `0`, or a variable, which is passed by its
  address.
- A reference to a sum type fits a parameter of the sum type.
- `sort_with_compare()` takes a comparison function for elements of any type.
- Any pointer is stored as a `voidptr`, and a `voidptr` fits any pointer parameter of a C
  function.
- Arrays have a header with a length, the address of the elements, a capacity and a slice flag.
  Slices, `.data`, `.cap`, `len = n`, `ensure_cap()` and appending within the capacity share
  elements as in standard V; slices that safe code stores are cloned.
- Dynamic and fixed arrays contain their structs, as in V: `&a[i]` is the address in the array, a
  value that is read from it is a copy, `.data` and `element_size` describe the same memory.
  Structs with `@[aligned]` keep their alignment in fixed arrays.
- `if x := a[i] {` for arrays.
- Struct fields have the offsets and sizes of C and nested structs are inline, so `sizeof(T)`,
  `&x.f.g` and memory functions agree with standard V for scalars and structs. Strings, arrays,
  maps, options, sums and enums take eight bytes, and fixed arrays are behind a pointer.
- Assignments, all compound operators, `++`, `--` and `<<` accept any target: nested fields,
  elements, map values, globals, embedded records and dereferenced pointers, also in multiple
  assignments.
- `mut` methods and the editing methods of arrays and maps accept nested receivers.
- `>>>`, and `/` and `%` with any divisor.
- C-style `for` loops with any clauses, which can all be empty.
- Ranges over every integer type, `_` for any loop variable and `for _, mut v` over maps in
  fields.
- `assert`, with an optional message, and `return a, b` in `or` blocks.
- `array.len` is assignable in an `unsafe` block.
- `if` and `match` give several values to a multiple assignment.
- Interface values keep a reference they were made from; `mut` methods are called on any interface
  field.
- A function can have up to 252 variables (64 before).
- Integer aliases keep their type as `if` and `match` values, keys and values of map literals, and
  after unary minus; `println` uses their `str` method.
- `!` and `?` in `main` end the program with a panic when the call fails; `?` after an option
  value and `!` after an index (`m[key]!`, `a[i]!`) pass a failure on.
- A method with a reference receiver (`fn (g &T)`) works on the object of the caller: it can call
  `mut` methods, write to fields in `unsafe` and return the receiver. Methods can change values
  behind a reference in an immutable variable.
- Statements continue after a call: `t.next().put(n)!`, `t.list()[1].show()`. `{ ... }` blocks
  have a scope and defers of their own.
- `mut x.y` and `mut x[i]` arguments also take the parts of an immutable `x`, as in V. The
  captured values of a closure are an exception.
- `$if 'text' == 'text'` compares string literals. Code after `exit()` in an `or` block is dropped
  or compiled as unreachable code.
- `x in [Variant, Other]` and `!in` test the variant of a sum type. A mutable `&Sum` variable
  returns as a `Sum` without `*`.
- Operations and shifts of untyped literals stay literals: `emit(x | (1 << 5) | 17)` for a `u32`
  parameter.
- `@[unsafe]` functions call each other without a block, `m[k].field` works on `map[K]&T` in
  `unsafe`, `&(p)[i]` and `*(&u32(&f))` work on pointers.
- Loops over unsigned counters with an inclusive bound (`i <= 255`, `i >= 0`) end after the last
  value, as in V. A `mut x T` argument can refer to another object (`x = other_reference`), `f =
  fn [f] ...` calls itself, and returned constant maps are copies.
- `cap` in an array literal with `len` reserves the memory, `a.flags.has(.is_slice)` and
  `a.offset` work, and an append to a slice never writes into the array.
- `&T(&a)` and `byteptr(&a)` for an array `a` give the address of its elements, as in V.
  `voidptr(&a)` is the address of the variable.
- `(&T(p))[i] = x` and its compound forms in `unsafe`. `sort()`, `sort_with_compare()` and
  `reverse_in_place()` of a slice of a fixed array change the array.
- Comparisons of captured reference arguments, and of operands in parentheses, compare addresses
  like those of the arguments themselves. A closure that captures a `mut p &T` argument without
  `mut` keeps the reference of that time.
- `a.data = p` and `a.cap = n` in `unsafe`, for arrays of numbers and pointers. `&[]T(a)` of a
  mutable variable refers to the variable, so it sees later appends.
- A variable, field or element passed for a `&string` or `&int` parameter is passed by address, as
  in V, so the callee can change it.
- `free()` in `unsafe` empties an array or a map in a variable, a field, an element or a `mut`
  argument, so its length is 0 afterwards. A slice keeps its length.
- Assignments evaluate the indices of their target and the value in the order of V. Targets whose
  indices V evaluates twice, such as `list[f()].table[k] += 1`, are rejected if that can be
  noticed.
- Fixed arrays of structs in the fields of a printed struct are not indented, as in V.
- `[]T{len: n, cap: m, init: x}` with every element type; `init` runs for each element and can use
  `index`, in fixed arrays too.
- Struct spread `S{...old, x: 1}`.
- Float literals round exactly like the standard compiler, including subnormal values; an overflow
  is an error. Binary literals `0b1010`.
- Implicit number conversions where standard V has them: any integer to any integer in
  assignments, fields, returns and array elements; only widening in call arguments.
- Arithmetic, bit and comparison operators between different integer types, with the result type
  and the signedness rules of standard V. Shifts accept any integer count.
- Every string and rune escape of V: `\a \b \f \v \e`, `\x41`, octal, `\u20ac`, `\U0001F600`, line
  continuations. Strings can contain zero bytes.
- Map literals `{'a': 1, ...m}` with the type of their first entry or of the context, also nested,
  in constants and field defaults. Field defaults can be any expression.
- `return f() or { none }` and `return f() or { error('x') }`.
- Array dimensions can be any constant integer expression, `[size * 2]u8{}`, and the elements
  `i64`, `i16`, `f32`, `rune`, enums and arrays of scalars.
- Expressions end where the standard parser ends them: `[1 -2]` has two elements, and a `-` or `+`
  on its own line begins a new value unless the line is indented further.
- Casts of integers, floats and bools to enums in `unsafe`, and between enum types, including
  `@[flag]` and `as u8` enums.
- `trim`, `drop`, `delete_many`, `grow_len` and `grow_cap` of an array in any assignable place.
- Clamped slices of strings and arrays: `s#[-3..]`, `a#[..-1]`, `s#[a..b]`.
- Maps whose keys are integer aliases can hold lists of named types, and map literals take alias
  keys and values.
- A `mut t T` argument or receiver stands for a reference where one is expected, as in `Node{
  parent: t }`, `items << t` or `&T(t)`, and `*t` copies it. `f(mut *p)` passes what a reference
  or a pointer to an array points at.
- `x in from .. to` and `!in` for integers and runes. An enum value can be an index of an array or
  a string.
- A fixed array fits where an array is expected: arguments, fields, results, elements and
  assignments.
- Maps with `u8`, `u16`, `i8`, `i16`, `rune`, `bool`, `f64`, `voidptr` and enum keys, and
  `i32`/`i64` keys with any named value; arrays `[]&u8`.
- A sum type's own `str()` in `println`, interpolations and containers; function literals as
  default values of fields; default values run only for the fields that a literal leaves out;
  `f32` compared with constant arithmetic; captures without `mut` copy the value.
- `>>>` of a signed integer has the unsigned type of the same width, as in V; `>>>=` keeps the
  type of the target.
- Flag enum methods `has`, `all`, `is_empty`, `set`, `clear`, `toggle`, `set_all` and `clear_all`.
- Functions and constants of `builtin`: `panic`, `panic_n`, `print`, `eprint`, `flush_stdout`,
  `int_min`, `int_max`, `malloc`, `vcalloc`, `tos` and related ones, `vmemcpy`, `vmemcmp`,
  `vmemset`, `max_int` and the other limits. The compiler loads `cmd/tools/vgpu/builtin/support.v`
  for them, which also declares the C functions that `builtin` declares. A panic prints `V panic:
  <message>` and exits with 1, without a stack trace. `free` does nothing. `tos` copies.
- A call of a `@[noreturn]` function ends an `or` block, an `if` or `match` arm and a function
  with a result.
- Shifts of 8 and 16 bit integers and any expression as a shift count.
- `C.atomic_*` of `sync.stdatomic`, `C.cpu_relax`, `C.__builtin_clz/ctz/popcount[ll]` and
  `C.__atomic_fetch_*` become ARM64 instructions (LSE atomics).
- `at_exit`, `_likely_`, `_unlikely_`, `IError(value)`, `copy`, comparisons with a plain `nil`,
  `C.stdin/stdout/stderr/environ`, `C.SIG_IGN/SIG_DFL/EOF/WNOHANG`.
- `Flag.zero()`, `~flags` and `unsafe { Enum(n) }`.
- References to sum types: `&Typ(value)`, and a `&Typ` where a `Typ` is expected, as in
  `walk(node.base)`.
- Numbers, runes and booleans take their own size in arrays, as in V and C. `&a[i]` and `a.data`
  (nil for an array without elements) therefore work with C functions, `vmemcpy` and pointer
  indexing. Other elements still take eight bytes, and `a.data` of them can only be compared.
- `a.element_size`, `a.push_many(ptr, n)` for any numeric element, `voidptr` arguments for `&T`
  parameters, and `usize` as a name of `uint`.
- Any `#include <...>` of a system header is accepted; C functions take `0`, `c'..'` literals and
  pointers of other number types.
- `f(mut *p)` and `f(mut &x)`.
- `vstring`, `vstring_with_len`, `vstring_literal` of `&u8`/`&char`, `arguments()`,
  `string_from_wide`, `utf32_to_str_no_malloc`, `map_clone_sharing_keys`, `v_gettid`,
  `vcurrent_hash`.
- `sort_with_compare` with callbacks for elements of any type, `compare_strings`, `.len` and
  methods through `&string`.
- `&x.field` and `&a[i]` of a sum as an argument or result; integers, strings and arrays for `&T`
  parameters.
- `array{data: p, len: n, ...}` and `string{str: p, len: n}` copy the memory; `.offset`,
  `.flags.has(.is_slice)` and `.data` of any array as a `voidptr`; `[]T(x)`.
- `*b`, `&[]T(b)` for array parameters, `&x.ptr` and `&global` as `voidptr`, `(&T(p))[i] = x`,
  `&(&T(p))[i]`, `push_many` for strings and sums.
- Maps have a hash index. A loop that deletes entries of its own map runs over a copy of it, as in
  V; other loops visit entries that the body adds.
- `array{data: p, len: n, cap: c}` shares the memory at p, and `.offset` and
  `.flags.has(.is_slice)` give the values of V.
- C text like c'abc' is a value of type &u8 anywhere, `is_lit` of strings works, and constants
  like 1 << 12 take the type of their context.
- A variable, field or element given for a `&string`, `&int` or `&[]T` parameter passes its
  address, as in V. `vbytes()` shares memory.
- String methods such as `index_u8`, `index_after`, `contains_any`, `fields`, `split_any`,
  `split_once`, `repeat`, `replace_each`, `match_glob`, `title` and `is_int`, and `max_int`,
  `min_i32` and the other limits. They are V code in `cmd/tools/vgpu/builtin`, which is loaded
  when a program uses one of them.
- `return none` and `return error(...)` in an `or` block of a function with several results.
- Strings keep their length, so they can hold NUL bytes. `bytestr()`, `hex()` and `\0` work for
  any bytes. `println` and `print` write their text with one system call.
- Arrays have `sort()`, `sort(a.x < b.x)`, `sorted()`, `sort_with_compare()`, `index()`,
  `last_index()`, `contains()`, `repeat()` and `reverse_in_place()`, and maps `values()`,
  `move()`, `clear()`, `delete()` and `reserve()`, each on any receiver such as
  `o.lists[name].sort()`.
- Interpolations take format specifiers as in V (`${x:08.3f}`, `${n:-5}`, `${n:x}`, `${s:10}`,
  `${p:p}`) and the types bool, rune, every integer and float, enums, aliases and types with a
  `str()` method. Floats print their shortest text. `builtin/format.v` does the work in V.
- Enums have a generated `str()`, and `println` takes any of these types.
- Strings have `f64()`, `f32()`, `parse_int()`, `parse_uint()` and `reverse()`, integers `hex()`,
  `hex2()` and `hex_full()`, and `u8` has `ascii_str()`.
- Arrays have `trim()`, `drop()`, `delete_many()`, `pop_left()`, `grow_len()`, `push_many()` and
  `cap`, which is always the length. `vbytes()` copies bytes from an address.
- The remaining string methods: `rsplit`, `rsplit_any`, `rsplit_nth`, `trim_indent`,
  `strip_margin`, `camel_to_snake`, `snake_to_camel`, `expand_tabs`, `format`, `substr_ni`,
  `substr_or`, `u8_array`, `is_hex`, `is_bin`, `is_oct`, `lfill`, `rfill`, `len_utf8` and others;
  `sort_by_len()` and `sort_ignore_case()`; `repeat()`, `bytes()`, `length_in_bytes()` of runes.
  They are in `builtin/text.v`.
- `println`, interpolation and `str()` take arrays, maps, structs, sum types, options and
  references, with the texts that V generates. They are in `builtin/parts.v`.
- Formats with variables such as `${name:-(width)}` and `${x:(width).(digits)f}`, `voidptr`
  values, `count(it > 1)` of arrays, `err.free()` and `p - q` of two pointers in `unsafe`.
- A call that returns `?T` or `!T` can be a statement, which ignores a failure, and the `or` block
  of a call with several results can end in such a call with its own `or` block.
- A call can have a comma after its last argument. Pointers to numbers and `voidptr` have an
  order. `&m` of a map can be an element of an array, and `p[key]` reads the map behind it in
  `unsafe`.
- A list of sum values makes a fixed array with `]!`, an array of bytes appends to an alias of
  `[]u8`, and a list of results dereferences `&Sum`.
- `string.is_lit` is 1 for text in the program and 0 for other text. `string{str: p, len: n,
  is_lit: x}` keeps `x` and `p`; its address has bit 1 set, and every other string address is a
  multiple of four. V reads 1 in a few more places, where it folds methods of literals or returns
  an empty literal.
- `$if` knows every target, compiler and build flag of V, also around declarations of a file
  without a `module` line; `@BACKEND` is `metal`.
- `@FN`, `@METHOD`, `@STRUCT`, `@MOD` (in the main module), `@LINE`, `@COLUMN`, `@OS`,
  `@PLATFORM`, `@FILE`, `@DIR`, `@VMODROOT`, `@VROOT` and `@VHASH`.
- `if a, mut b := f() {` for functions with several results, and `if mut x := f() {`.
- Several `_` parameters.
- Function literals, closures with copied and `mut` captures, and arrays, fields and results of
  function values. A closure is a heap block whose address has the low bit set.
- `spawn` with methods, function values, function literals, variadic functions and `mut` arguments
  that are references.
- Generic functions called without a type argument, `$if T is $int` and `$if T is $float`.
- Casts of pointers such as `&Node(ptr)` and `&u32(ptr)`.
- `select` with sending and receiving arms, `else` and a timeout; `close()`, `len`, `cap` and
  `closed` of channels; `<-ch or {}`, `<-ch?` and `if x := <-ch`. The runtime of channels is
  `builtin/channel.v`.
- `sizeof` of pointers and of records of scalars and pointers, whose fields take eight bytes each.
- Casts of integers to `voidptr` and of `bool` to numbers.
- `mut static` variables with a literal value. Sends to channels in fields, elements and results.
- `a, b := if c { x, y } else { z, w }`, also with `match`, statements and calls in the arms.
- Structs that embed `Error` as `IError` values anywhere, and `IError(value)`.
- Labels of loops with `break name` and `continue name`, and `goto` back to a label.
- `value?` of an option in a variable.
- A `mut` or `&` receiver and a `mut` parameter of a struct type can be returned, stored in a
  field or appended to an array as a reference.
- `mut a[i..j]` arguments for arrays of numbers, booleans, enums and strings. The callee gets a
  copy whose elements go back after the call.
- Plain `{ ... }` blocks, `$if 'a' == 'b'`, statements such as `f().g()!`, a `return` after
  `exit()`, and calls with several results in an `or` block.
- `?bool`, static references, `.5` literals, and `sort_with_compare()` with functions that take
  references to numbers.
- `f(a: 1)` for a last parameter of any struct type, with a field per line, `mut []T{}` arguments,
  `*(p + n) = x`, channels compared with `==`, and pointers compared with `0`.
- References to number, string and boolean variables (`p := &n`) can be stored and returned.
  `a[i..j] or { ... }` and `a[i..j]!`.
- `&rune`, `trim_space_left()`, `trim_space_right()`, `rune.bytes()`, and `c'...'` for a `voidptr`
  parameter.
- `(*p)++` and `(*p)--` in safe code, `(*p) = x` in unsafe code.
- `defer` in value blocks: the arms of `x := if`, `match` and `unsafe`, and `or` blocks.
- `if _ := f()` with a function that returns `!`.
- `strings.Builder{}`, and methods that change a `&strings.Builder` field.
- Loops read a variable, field or element that they iterate over, and the second bound of a range,
  again for each iteration, like standard V. `for x in queue { queue << y }` visits the new
  elements. A loop over a map visits entries that the body adds. With `m.delete(k)` in its body,
  it iterates over a copy. An assignment to the map or `clear()` in the body is not supported.
- `&Variant(sum_reference)` is the value of the sum. The text of an enum value without a name is a
  signed number, unless the enum has an unsigned type.
- `clone()`, `reverse()`, `sorted()`, `repeat()` and `init:` copy inner arrays as well, at most 8
  levels deep.
- `copy(mut a, b)` takes arrays of any scalar, string, reference or array elements. Both arrays
  must have elements of the same size.
- A `mut` argument also selects the instance of a generic function.
- `mut *p` takes a reference to a map if the called function only changes its entries.
- A function can have 510 variables at once (252 before).
- `?&T` is a type for variables, fields and parameters, also in `?&T(none)`.
- The two variables of `for k, v in x` can hide a variable outside of the scope around the loop,
  like in V.

## Execution

The V driver reads files and passes the bytes and offsets to Metal. The Objective-C bridge
submits five ordered dispatches in one command buffer. It caches the queue and pipelines
per calling thread. The bootstrap tool retains buffers up to 16 MiB each.
Each import round and the final result require one host wait.

1. One worker per file tokenizes its byte range, selects active declarations and identifies
   types and integer aliases in temporary code storage. Embedded files have no tokens.
2. The index pass reserves type identities in file order and indexes signatures and body
   spans. Independent startup types resolve in parallel before ordered constant resolution.
   Explicit generic calls reserve one body worker per declaration and concrete type.
   The device uses the object buffer for its name table and returns up to 64 distinct missing
   import paths as source spans per round. The host appends the files and resubmits.
3. One worker per function parses statements, resolves locals and calls, and emits arm64
   instructions. Each embedded file gets a worker to emit its literal and address.
   The expression parser uses an explicit operator stack.
4. The GPU follows calls and function addresses from the main module and startup code.
   It drops unused imported bodies, external symbols and generic instances before reporting
   body errors. File and signature errors still apply to all imports.
   Workers compute text and relocation offsets for contiguous ranges. One worker combines
   their counts in order. Workers apply their range offsets before a single writer orders
   startup calls and writes Mach-O metadata.
5. One worker per function resolves calls and callback addresses and writes instructions
   and relocations directly into the object. The host receives the final object or a diagnostic.

The host writes the object and invokes Apple's `ld` with libSystem when linking is requested.
No host compiler processes the input program. The device algorithms in `frontend.h`,
`arm64.h` and `macho.h` use a shared pointer and buffer layout. Metal address spaces and
entry points live in the two `.metal` files. A future CUDA implementation needs its own
dispatch bridge, address space definitions and kernels calling the same device routines.
The target architecture and object format are independent of the compute API.
