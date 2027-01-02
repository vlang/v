# wit

`wit` parses, validates and prints [WIT] (WebAssembly Interface Types) documents, generates V
declarations for them, and wraps core modules into components. It is written in V and does not
need other tools.

The module is experimental. The generated code has the types and the function signatures, but the
function bodies are stubs that panic: it does not convert values for the Canonical ABI.

## Usage

```v
import wit

fn main() {
	src := '
package example:demo@0.1.0;

interface files {
	record entry { name: string, size: option<u64> }
	resource dir {
		constructor(path: string);
		list-all: func() -> result<list<entry>, string>;
	}
}
'
	doc := wit.parse(src)!
	wit.validate(doc)!
	println(doc.str()) // WIT
	println(doc.to_v()!) // V
}
```

- `parse` checks the syntax and returns a `WitDoc`.
- `validate` checks names, types, cycles and feature gates.
  Use `validate(doc, partial: true)` for one file of a package that has several files: interfaces
  and worlds that the file does not declare are then accepted.
- `WitDoc.str` prints WIT. Parsing the output gives a document that is equal to the first one.
- `WitDoc.to_v` validates the document like `partial: true` does, and returns V source.

- `wrap_component` makes a component from a core module and a world, see [Components](#components).
- `wit_cabi_size_align` returns the size and the alignment of a type in linear memory.

Errors are of type `WitError`, with a `code`, a `message`, and the `line` and `column` of the
problem. Comparing two documents with `==` ignores the positions of their nodes.

## Supported WIT

- packages with semantic versions, and file level `use` with `as`
- interfaces: `use`, functions, and all kinds of types
- worlds: `import` and `export` of interfaces, paths, functions and inline interfaces, `include`
  with renaming, `use`, and type declarations
- resources with constructors (also fallible ones), methods and static functions
- all built-in types, including fixed-length lists, `map`, `future`, `stream` and `error-context`
- `async` functions
- the `@since`, `@unstable` and `@deprecated` feature gates

Limits:

- Nested packages (`package a:b { ... }`) and nested package names (`a:b:c`) are not supported.
  They give an `error_unsupported` error.
- Types can be nested 128 levels deep.
- Comments are not part of the document, so `WitDoc.str` does not print them.
- Interfaces and worlds of other packages are not loaded. References to them are accepted without
  checking that they exist. References to the document's own package need the same version as the
  package declaration, and are checked.
- Names that only differ in case are duplicates, except for the members of a resource.
- Feature gates are checked, but they do not remove items from the document.

## Generated V code

The code has no `module` clause. All interfaces and worlds share one namespace: a name that is
already used gets the name of its interface as a prefix, and a number if that is not enough.
V keywords, names of `builtin` and single letter type names get a trailing `_`.

| WIT | V |
| --- | --- |
| `s8` to `s64`, `u8` to `u64` | `i8` to `i64`, `u8` to `u64` |
| `char` | `rune` |
| `list<T>`, `list<T, N>` | `[]T`, `[N]T` |
| `map<K, V>` | `map[K]V` |
| `option<T>` | `?T`, or a helper struct with a `?T` field if it is nested or has an alias |
| `tuple<A, B>` | a helper struct with the fields `f0` and `f1` |
| `result<T, E>` as a function result | `!T`; a comment names the error struct that carries `E` |
| `result<T, E>` in other places | a sum type of an `_ok` and an `_err` struct |
| `variant` | a sum type with one struct for each case |
| `flags` | the smallest of `u8`, `u16`, `u32` and `u64` that has enough bits, and constants |
| `own<R>` or `R`, `borrow<R>` | `R`, `&R` |
| constructor, static function of `r` | the functions `new_r` and `r_name` |

Limits:

- Types of interfaces that are not in the document, and `future`, `stream` and `error-context`,
  become empty structs. A comment tells which type each one stands for.
- `async` functions become ordinary functions, with a comment.
- `flags` with more than 64 members give an `error_unsupported` error.
- Imports and exports of a world both become stubs. The functions of an included world are only
  generated for the world that declares them, without the renames of the `include`.

## Components

`wrap_component(core, doc, world)` wraps a core WebAssembly module into a component that exports
exactly the functions of the world, with the names and types of the WIT. An empty `world` selects
the only world of the document:

```v
import wasm
import wit

fn main() {
	mut m := wasm.Module{}
	mut func := m.new_function('add_one', [.i32_t], [.i32_t])
	func.local_get(0)
	func.i32_const(1)
	func.add(.i32_t)
	m.commit(func, true)

	doc := wit.parse('
package example:math;

world calculator {
	export add-one: func(x: u32) -> u32;
}
')!
	component := wit.wrap_component(m.compile(), doc, 'calculator')!
	assert wasm.is_component(component)
}
```

- The core function of the export `add-one` is named `add-one`, or else `add_one`. Its signature
  has to match the WIT. Other exports of the core module do not become part of the component.
- Parameters and results can have primitive types, `string`, and aliases of these.
- Strings need an exported memory, and string parameters also need an exported `cabi_realloc`.
  `v -b wasm -d wasm_cabi` provides both.
- The imports of the core module are not in the WIT. They become component imports with names like
  `imp0-wasi-snapshot-preview1-fd-write`, which only pass numbers. Tools that compare the
  component with the world, like `wasm-tools component targets`, report them.

These give an error, as the component would not have the interface that the WIT describes:

- other types in exported functions, including `enum` and `flags`
- `async` functions, and functions that need more than 16 core parameters, where a string needs two
- `include`, and imports and exports of interfaces
- imports of functions
- core functions that are missing or have another signature

## Layouts

`wit_cabi_size_align(doc, scope, t)` returns the size and the alignment that the Canonical ABI
gives a type in 32-bit memory. `scope` is the interface or world that declares or uses the type:

```v
import wit

fn main() {
	doc := wit.parse('
package example:shapes;

interface shapes {
	record point { x: u32, y: u32, visible: bool }
	type triangle = list<point, 3>;
}
')!
	size, align := wit.wit_cabi_size_align(doc, 'shapes', wit.named_type('triangle'))!
	assert size == 36
	assert align == 4
}
```

Types of interfaces that are not in the document, empty records, tuples and `flags`, `flags` with
more than 32 members, and types of 2 GB or more have no layout and give an `error_no_layout` error.

[WIT]: https://github.com/WebAssembly/component-model/blob/main/design/mvp/WIT.md
