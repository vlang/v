# Comptime in depth

> The rule that branches are excluded is in the parent skill. This reference
> covers: every supported `$` form, custom flags, reflection, and embed files.

Anything beginning with `$` is evaluated while the compiler runs, not while the
program runs. The `$if` branches are **removed from the generated C entirely** on
a platform that does not match, which is the only reason a platform-specific
import inside one is safe.

## The forms

| Form | What it does |
| --- | --- |
| `$if` | choose code at compile time |
| `$for` | unroll a loop at compile time |
| `$name(args)` | call a V function at compile time |
| `$comptime(expression)` | execute V code at compile time |
| `$compile_error` | stop the build with a message |
| `$compile_warn` | report without stopping |
| `$embed_file` | inline a file's bytes or text |
| `$embed_dir`, `$embed_files` | inline a directory or glob as an `EmbeddedFS` |
| `$tmpl` | render a template |
| `$html` | render an escaped HTML template |
| `$env` | read an environment variable |
| `$d` | read a `-d name=value` define |
| `$res` | embed an Android resource |
| `$pkgconfig` | query pkg-config |
| `$typeof`, `$sizeof`, `$isreftype`, `$__offsetof`, `$dump` | aliases of `typeof`, `sizeof`, `isreftype`, `__offsetof`, `dump`; prefer those |

The name in a `$d` or `$env` expression must be a string literal.

```v failcompile nofmt
fn main() {
	println($env(5))
}
```

```v failcompile nofmt
fn main() {
	println($d(5, 5))
}
```

Pass a name and a default value to `$d`. Omitting the default is an error.

```v failcompile nofmt
fn main() {
	println($d('size'))
}
```

Both `dump` and `$dump` require an expression.

```v failcompile nofmt
fn main() {
	dump()
}
```

For a V struct, `__offsetof` requires an existing field.

```v failcompile
struct Record {
	value int
}

fn main() {
	println(__offsetof(Record, missing))
}
```

## Execute ordinary V functions

Prefix a call with `$` when its result must be computed during compilation: `$sum_to(10)` is the
same as `$comptime(sum_to(10))`. Use `$comptime(expression)` for any other expression. The regular
compiler evaluates both without an additional flag. Use `$comptime { ... }` for multiple steps.
The last expression gives the block its value. Runtime locals are unavailable during evaluation.
Compilation fails if evaluation fails.

```v
fn sum_to(n int) int {
	mut total := 0
	for i in 1 .. n + 1 {
		total += i
	}
	return total
}

const total = $sum_to(10)

fn main() {
	text := $comptime {
		n := total
		n.str()
	}
	assert text == '55'
}
```

`meta_reference_test.v` checks this example using the regular compiler. See
[`doc/meta.md`](../../../../../doc/meta.md) for supported values and evaluation limits.

To select a type for a declaration, declare the function with `comptime fn` and return `type`.

```v
comptime fn word(bits int) type {
	if bits == 32 {
		return u32
	}
	return u64
}

type Word = $word(32)

fn main() {
	assert sizeof(Word) == 4
}
```

For a fixed layout, return an anonymous struct directly. When exporting a type from a public
function, place the fields that callers can access under `pub:`. A generic function can use
its type parameters in the fields. Each call substitutes the supplied types into the layout.

For a computed layout, start with `mut s := $struct()` and call `s.add_field(name, type)`
in an ordinary `for` loop. Names must be unique V field identifiers. Fields keep their
insertion order.

```v
pub comptime fn point_type[T]() type {
	return struct {
	pub:
		x T
	}
}

comptime fn columns(n int) type {
	mut s := $struct()
	for i in 0 .. n {
		s.add_field('col_${i}', int)
	}
	return s
}

type Point = $point_type[int]()
type SmallPoint = $point_type[u16]()
type Row = $columns(2)

fn main() {
	assert sizeof(SmallPoint) == 2
	p := Point{ x: 20 }
	row := Row{ col_0: p.x, col_1: 22 }
	assert row.col_0 + row.col_1 == 42
}
```

Use ordinary formatted interpolation or `.str()` to build strings during meta evaluation.
Arrays, maps, and default struct strings retain their runtime formatting, including nested
values and pure V custom `str` methods. Widths and precisions must also be available at compile
time. `meta_reference_test.v` compares a formatted aggregate report with its runtime result.

Layout queries require a concrete target. Meta evaluation rejects empty aggregate layouts,
including aggregates containing empty fields, because their size depends on the target C compiler.
It also rejects layout queries for portable C output (`-os cross`).
`meta_reference_test.v` checks both rejected forms.

Do not use `-check-overflow` for programs containing compile-time requests; the compiler rejects
this combination, including when the option comes from `VFLAGS`. `meta_reference_test.v` verifies
these option errors.

During compile-time evaluation, converting a type alias that implements `IError` to an interface
produces a compilation error. `meta_reference_test.v` checks this for an alias of a struct.

Compile-time evaluation can follow an enum initializer to an implicitly numbered member
of an enum declared later.

```v
enum Early {
	value = int(Later.next)
}

enum Later {
	first = 40
	next
}

fn main() {
	assert $comptime(int(Early.value)) == 41
}
```

## Built-in `$if` conditions

`windows`, `linux`, `macos`, `freebsd`, `openbsd`, `netbsd`, `dragonfly`, `android`,
`ios`, `js`, `wasm32`, `tinyc`, `gc_boehm`, `gcc`, `clang`, `msvc`, `tcc`,
`debug`, `prod`, and their negations with `!`.

A type name on the right of `$if T is ...` must resolve even inside a generic function.

```v failcompile
fn check[T](value T) {
	$if T is MissingType {
		println(value)
	}
}

fn main() {
	check(1)
}
```

## Struct type checks

Use `$if T is $struct` to select a concrete struct value. A pointer to a struct and an
interface value, including `IError`, do not match.

```v
struct Item {
	x int
}

fn kind[T](value T) string {
	$if T is $struct {
		return 'struct'
	} $else {
		return 'other'
	}
}

fn main() {
	item := Item{1}
	assert kind(item) == 'struct'
	assert kind(&item) == 'other'
	assert kind(IError(none)) == 'other'
}
```

## Custom flags

A flag you define needs the `?`. Without it, `$if my_feature {` reads the name as
an identifier: it works while you build with `-d my_feature`, and the build fails
with `undefined ident: my_feature` as soon as someone builds without it.
The diagnostic suggests passing `-d my_feature` or using `$if my_feature ?`.
Put default-on behavior in the optional condition's `$else` branch. These forms and
the diagnostic are checked by `custom_flag_diagnostic_test.v` under `vlib/v/skills/`.

```v ignore
// Enabled by: v -d my_feature
$if my_feature ? {
    import mycompany.feature
}
```

The standard library uses this throughout, for example `$if trace_ssl ?` and
`$if ownership ?`.

## Imports belong inside the $if

This is the whole trick:

```v ignore
$if windows {
    import sys.windows as wsys
}
$if linux {
    import sys.linux
}
```

A runtime `if` cannot do this, because the symbol is resolved before the branch
runs:

```v ignore
// Does not compile on Linux: wsys does not exist there.
if os.user_os() == 'windows' {
    wsys.something()
}
```

## $for is unrolled

There is no loop variable at runtime. Each iteration is its own code, so `$for` is
for generating repeated declarations, not for iterating a runtime collection:

```v ignore
$for field in Config.fields {
    $compile_error('Config needs a field named ${field.name}')
}
```

For reflection over types at runtime there is none — that is what `$for` is for.
See `v-memory` for the `unsafe` escape hatch when you genuinely need a type
parameter.

Inside a field loop, use `field.attributes` for typed metadata. The legacy `field.attrs`
string array is deprecated. Narrow each attribute with `$if attr is Schema` before reading
schema fields or calling schema methods. Omitted arguments use the schema's defaults.
In this example, only the field with `@[Enabled]` instantiates `run_item`.

```v
@[attribute]
struct Enabled {
	label string = 'item'
}

fn (e Enabled) matches(name string) bool {
	return e.label == name
}

struct Item {}

fn (i Item) run() int {
	return 7
}

struct Config {
	ignored int
	item    Item @[Enabled]
}

fn run_item[T](item T) int {
	return item.run()
}

fn main() {
	config := Config{}
	$for field in Config.fields {
		$for attr in field.attributes {
			$if attr is Enabled {
				assert attr.matches(field.name)
				assert run_item(config.$(field.name)) == 7
			}
		}
	}
}
```

`Type.attributes` lists the attributes of a declaration. A type alias without attributes of
its own uses those of its target, following alias chains to the first declaration that has any.

```v
@['target']
struct Target {}

type Inherited = Target
type Chained = Inherited

@['own']
type Own = Target

fn attribute_names[T]() []string {
	mut names := []string{}
	$for attr in T.attributes {
		names << attr.name
	}
	return names
}

fn main() {
	assert attribute_names[Inherited]() == ['target']
	assert attribute_names[Chained]() == ['target']
	assert attribute_names[Own]() == ['own']
}
```

Use `item.$(field.name)` inside a field loop. A generic receiver does not make an
undeclared name in `$(...)` valid.

```v failcompile
struct Item {
mut:
	value int
}

fn clear_fields[T](item T) {
	mut copy := item
	$for field in T.fields {
		copy.$(fieldname) = 0
	}
}

fn main() {
	clear_fields(Item{})
}
```

A field whose type is a sum type can list its variants. Narrow the field type
with `$if field.typ is $sumtype` first:

```v
type Choice = int | string

struct Example {
	choice Choice
}

fn main() {
	mut names := []string{}
	$for field in Example.fields {
		$if field.typ is $sumtype {
			$for variant in field.typ.variants {
				names << typeof(variant.typ).name
			}
		}
	}
	assert names == ['int', 'string']
}
```

## $embed_file

`$embed_file` returns an `EmbedFileData`, not a string: call `.to_string()` or
`.to_bytes()` for the contents. A typical hosted
development build reads the file from disk on first use. Builds with `-prod`
embed the bytes. Android and `wasm32` builds embed them even without `-prod`.

`$embed_dir` and `$embed_files` follow the same rules and return an
`EmbeddedFS`, a read-only filesystem that implements the `io.fs` interfaces.
Names starting with `.` or `_` are skipped unless `all` is passed.
The file list is fixed at build time. In builds that read from disk, `.live()`
rescans the directory on each use. When the bytes are embedded, including on
`wasm32`, `.live()` returns the same static filesystem.

```v
import io.fs
import v.embed_file

const file = $embed_file('@VEXEROOT/vlib/v/embed_file/tests/embed_dir/a.txt')
const assets = $embed_dir('@VEXEROOT/vlib/v/embed_file/tests/embed_dir')
const texts = $embed_files('@VEXEROOT/vlib/v/embed_file/tests/embed_dir/**/*.txt')

fn main() {
	assert file.to_string() == 'alpha\n'
	assert fs.read_file(assets.live(), 'a.txt')! == file.to_bytes()
	assert fs.read_file(texts.live(), 'a.txt')! == file.to_bytes()
	$if wasm32 || android || prod {
		assert assets.live() is embed_file.EmbeddedFS
		assert texts.live() is embed_file.EmbeddedFS
	}
}
```

## Verification

A comptime mistake surfaces at build time, so the checker is the test:

```bash
v -check path/to/file.v
```

For a conditional import, check the branch you are not building too, by passing
the opposite flag — otherwise only one half of the code is ever compiled:

```bash
v -check -d my_feature path/to/file.v
```
