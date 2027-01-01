# von

`von` (V Object Notation) reads and writes typed `.von` configuration files
using V-native struct-literal syntax. It is independent of `v.mod` and the V
compiler's module lookup, so `.von` files can live beside V sources.

## Format

```
App {
	// line comments are allowed
	name: 'my-service'
	port: 8080
	ratio: 0.75
	debug: true
	hosts: ['localhost', '127.0.0.1']
	db: {
		host: "db.local"
		port: 5432
	}
	labels: { env: 'prod', tier: 'web' }
}
```

- The document starts with a root keyword, an identifier followed by `{ ... }`.
  By default `decode[T]` expects `T.name` as that keyword; `root: 'Settings'`
  overrides it for both decoding and encoding.
- Fields are written as `name: value`. Commas between fields are optional and
  a trailing comma is allowed. `//` comments run to the end of the line.
- Values are quoted strings (`'...'` or `"..."` with `\\`, `\'`, `\"`, `\n`,
  `\r`, `\t` escapes), bare words (strings), `true`/`false`, signed decimal
  integers, decimal floats, `[ ... ]` arrays, and `{ ... }` nested objects.
- `encode` produces deterministic text: struct fields in declaration order,
  sorted map keys, and tab indentation. `//` comments are not written back.

## Typed read and write

`decode[T]` and `from_file[T]` map a document into a struct; `encode[T]` and
`to_file[T]` write it back. Native field initializers are kept when a key is
absent. `@[skip]` ignores a field, `@[von.Von('key')]` renames it (or
`import von { Von }` and `@[Von('key')]`), and `@[required]` rejects a missing
key. `strict: true` rejects unknown keys.

Supported field types are `string`, `bool`, signed and unsigned integer widths,
`f32`, `f64`, integer-backed enums (decoded
from an integer), `?T` optional values (omitted when `none`), arrays, maps
with `string` keys, and nested structs. Type mismatches, duplicate keys, and
integer overflow return `von.Error` carrying the path, line, column, and
expected type; values are never silently coerced.

```v
import os
import von

struct Db {
	host string
	port int = 5432
}

struct App {
	name  string
	port  int
	debug bool
	hosts []string
	db    Db
}

fn main() {
	dir := os.join_path(os.vtmp_dir(), 'von_example')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'app.von')
	cfg := App{
		name:  'my-service'
		port:  8080
		debug: true
		hosts: ['localhost', '127.0.0.1']
		db:    Db{ host: 'db.local' }
	}
	von.to_file(path, cfg)!

	loaded := von.from_file[App](path)!
	assert loaded.name == cfg.name
	assert loaded.port == 8080
	assert loaded.db.port == 5432 // default preserved
	println(von.encode(loaded))
}
```

## Untyped documents

`parse` returns a `Document` with an ordered list of `Field`s and recursive
`Value`s for dynamic inspection or editing; `encode_document` renders it.

```v
import von

fn main() {
	doc := von.parse("Settings { timeout: 30 tags: ['a', 'b'] }")!
	assert doc.root == 'Settings'
	assert doc.fields.len == 2
	println(von.encode_document(doc))
}
```
