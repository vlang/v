# von

`von` (V Object Notation) reads and writes typed `.von` configuration files
using V-native struct-literal syntax. It is independent of `v.mod` and the V
compiler's module lookup, so `.von` files can live beside V sources.

## Format

```
// application config
App {
	// server settings
	name: 'my-service' // service name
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
  `\r`, `\t`, `\u00XX` escapes), triple-quoted raw multiline strings
  (`'''...'''` or `"""..."""`), bare words (strings), `true`/`false`, `null`,
  decimal integers, radix integers (`0x`, `0o`, `0b` with `_` separators),
  V-style backtick char literals (`` `A` ``), decimal floats, `.Variant` enum
  literals, `[ ... ]` arrays, and `{ ... }` nested objects.
- `encode` produces deterministic text: struct fields in declaration order,
  sorted map keys, and tab indentation. Typed `encode[T]` does not write
  comments; `encode_document` preserves header, leading, and trailing comments
  captured by `parse`. Comments after the last field of an object are dropped.

## Typed read and write

`decode[T]` and `from_file[T]` map a document into a struct; `encode[T]` and
`to_file[T]` write it back. Native field initializers are kept when a key is
absent. `@[skip]` ignores a field, `@[von.Von('key')]` renames it (or
`import von { Von }` and `@[Von('key')]`), and `@[required]` rejects a missing
key. `strict: true` rejects unknown keys, while still accepting `@[skip]` keys.

Supported field types are `string`, `bool`, signed and unsigned integer widths,
`f32`, `f64`, integer-backed enums, `?T` optional values (omitted when `none`
as a struct field, written as `null` in arrays and maps), arrays, maps with
`string` keys, and nested structs. `from_von(value von.Value) !` and
`to_von() von.Value` methods on a struct or enum override its representation,
for example to map `.Variant` literals to enum members.

Type mismatches, duplicate keys, and integer overflow return `von.Error`
carrying the path, line, column, and expected type; values are never silently
coerced. Encoding a non-finite float panics instead of writing `nan` or `inf`.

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

## Documents and comments

`parse` returns a `Document` with ordered `Field`s, recursive `Value`s,
`header_comments`, and per-field `leading_comments`/`trailing_comment`.
`encode_document` renders it back with comments intact; `value(path)` and
`set(path, value)` read and update dotted or indexed paths such as `db.host`
and `hosts[0]`, creating missing objects and extending arrays.

`vlib/config` can also load `.von` files directly via `config.load[T](files:
['app.von'])`.

```v
import von

fn main() {
	mut doc := von.parse("// config
	Settings {
		// server port
		port: 8080 // listening
		db: { host: 'localhost' }
	}")!
	assert (doc.value('port') or { von.Value(i64(0)) } as i64) == 8080
	doc.set('port', von.Value(i64(9090)))!
	doc.set('db.options.timeout', von.Value(i64(30)))!
	println(von.encode_document(&doc))
}
```
