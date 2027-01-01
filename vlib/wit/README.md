# wit

`wit` parses, validates and prints [WIT] (WebAssembly Interface Types) documents, and generates
V declarations for them. It is written in V and does not need other tools.

The module is experimental. The generated code has the types and the function signatures, but the
function bodies are stubs that panic: there is no code for the Canonical ABI.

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

[WIT]: https://github.com/WebAssembly/component-model/blob/main/design/mvp/WIT.md
