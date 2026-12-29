> `json2` replaces the removed cJSON based `json` module. `v fmt -w file.v`
> rewrites the usual `json.decode(T, s)`, `json.encode(x)` and
> `json.encode_pretty(x)` calls to `json2`, and leaves code it cannot rewrite
> safely unchanged. By hand:
>
> - `json.decode(T, s)` becomes `json2.decode[T](s)`
> - `json.encode(x)` becomes `json2.encode(x, escape_unicode: true, time_as_unix: true)`
> - `json.encode_pretty(x)` becomes `json2.encode(x, prettify: true, legacy_layout: true,
>   escape_unicode: true, time_as_unix: true)`
>
> These options keep the output of the old module: non-ASCII characters escaped as
> `\uXXXX`, `time.Time` values as Unix timestamps, and its tab based pretty layout.
> One difference remains: a `@[raw]` field, or a string that receives a JSON object
> or array, holds the JSON text exactly as written, while the old module returned it
> without whitespace.
>
> `json.decode(?T, s)` has no direct counterpart, since V does not accept `?T` as a
> type argument, and vfmt leaves such files unchanged: decode `T` with
> `json2.decode[T](s)`, and handle a `null` input yourself.
>
> `json.encode(x)` wrote a sum type value narrowed by `x is Cat` or `match x` as the
> whole sum type, with its `_type` field, while `json2.encode(x)` writes the narrowed
> variant. vfmt leaves such files unchanged as well: cast the value back to its sum
> type, as in `json2.encode(Animal(x), escape_unicode: true, time_as_unix: true)`.
>
> A type with its own `to_json()` method (or the deprecated `json_str()`), such as
> `big.Integer`, is written by `json2.encode` through that method, while the old module
> ignored it and wrote the type's fields. vfmt migrates these calls too, since it does
> not resolve types, so check the output of such types after migrating. Decoding is not
> affected: the `from_json_*` methods only handle a JSON string, number, boolean or
> `null`, so objects written by the old module still decode field by field.
>
> `json2.decode` also accepts an enum value given as the number of one of its members,
> for an enum without `@[json_as_number]` too, as `json2.encode(x, enum_as_int: true)`
> writes it; the old module only accepted the member's name there. Other numbers are
> still rejected.

`json2` is an experimental JSON parser written from scratch on V.

Aliases of `Any` decode through the selected concrete variant, including at the
root of a JSON value or as array and map elements.

Struct field metadata is cached per type for the lifetime of the process. The cache uses
persistent heap storage, so a type can be encoded or decoded for the first time inside an
`arena` allocation scope or a `-prealloc` request scope without a separate warm-up call.

## Typed map keys

Integer map keys are parsed as the declared integer type with range checks. Invalid
numeric text and values outside that type's range return errors, including with the
default decoding options. For example, decoding `{"256":1}` as `map[u8]int` fails.

A `rune` map key is a string containing exactly one Unicode character. Encoding and
decoding preserve that character, including non-ASCII keys. Code that used numeric
text such as `"65"` for the code point of `A` should use `"A"` instead. A digit key
such as `"1"` means the character `1`; empty and multi-character keys are rejected.
`json2.decode[map[rune]int](json2.encode(values))` round-trips the rune keys.

## Nesting depth limit

JSON and JSON5 accept up to 512 nested arrays or objects. Exceeding the parser
limit returns `JsonDecodeError` for standard JSON and `JsonScanError` for JSON5.
Decoding text into dynamic `Any` values has an additional 256-container limit
because building the tree uses several decoder frames per level. This applies to
`parse`, `parse_text`, and `Any` fields or elements; exceeding it returns a
positioned `JsonDecodeError`. Typed decoding without `Any` retains the 512-level
parser limit. The Any limit counts only dynamic containers; nested typed recursion
also consumes the runtime stack.

## JSON5

Use `decode_json5` to decode JSON5 and set `json5: true` on the encoding options to encode it:

```v
import json2

struct Config {
	name string @[json: 'displayName']
	port int = 8080
}

fn main() {
	cfg := json2.decode_json5[Config]("{displayName: 'V', port: 0x1F90,}")!
	text := json2.encode(cfg,
		json5:           true
		single_quotes:   true
		unquoted_keys:   true
		trailing_commas: true
		prettify:        true
		indent_string:   '  '
	)
	println(text)
}
```

JSON5 decoding accepts comments, bare object keys (including `\uXXXX` escapes), single quotes,
trailing commas, hexadecimal numbers, leading `+`, leading or trailing decimal points, `Infinity`
and `NaN`. Strings support JSON5 escapes and escaped line continuations, including
UTF-16 surrogate pairs. Malformed escapes return a `JsonScanError` with a line and column.
Decimal integer parts cannot have leading zeros: `01` and `00.5` are rejected.
Bare keys follow [ECMAScript `IdentifierName`](https://262.ecma-international.org/5.1/#sec-7.6)
categories using Unicode 15.0.0:
letters (Lu, Ll, Lt, Lm, Lo, Nl), `$` and `_` may start a key; Mn and Mc marks,
Nd decimal digits, Pc connectors, U+200C and U+200D may also continue it.
Other numbers (No) and enclosing marks (Me) require quoted keys.
Numeric literal keys such as `{42: 1}` and `{0x10: 1}` are rejected; quote the keys instead.
Bare `null`, `true`, `false`, `Infinity` and `NaN` are valid identifier keys, while
signed forms such as `+Infinity` and `-NaN` require quotes.
All Unicode space separators are accepted between tokens, including U+1680 and U+2000.
Escaped digits `\1` through `\9` are rejected, and `\0` cannot precede another decimal digit.
Typed decoding errors report their location and context in the original JSON5 input.
Columns count Unicode code points, excluding an initial BOM; tabs occupy eight columns.
Error previews keep complete runes, limit their prefix and highlighted span to 50 columns,
and expand tabs to spaces so the underline aligns with the displayed text.
CR, LF, CRLF, U+2028 and U+2029 are counted as JSON5 line terminators.
Raw LF and CR in strings are rejected; use a backslash line continuation or a string escape.
Unescaped U+2028 and U+2029 are allowed in strings, as specified by
[JSON5 section 5.2](https://spec.json5.org/#separators).
Decoded strings, raw fields and retained scalar-hook inputs own their text in both dialects.
File contents, normalized decoding buffers and `decode_any` serialization buffers are released
after decoding; returned values remain valid independently of those buffers.

`single_quotes`, `unquoted_keys` and `trailing_commas` only affect encoding when
`json5: true`. Otherwise the existing JSON output is unchanged. Bare keys are used
only for valid identifiers; other keys are quoted and escaped. `prettify`,
`indent_string`, `newline_string`, `escape_unicode` and the other encoding options
work in either dialect. Trailing commas also work in compact output.
JSON5 strings escape U+2028 and U+2029 with either quote style, even without `escape_unicode`.

JSON5 encodes non-finite floats as `Infinity`, `-Infinity` and `NaN`; ordinary JSON
continues to encode them as `null`. Typed integer decoding preserves 64-bit values,
including hexadecimal integers, and rejects values outside the target's range.
Floating-point decoding accepts hexadecimal integers beyond 64 bits, rounding to
floating-point precision; values exceeding the float range become signed infinity,
as with decimal JSON5 numbers. Dynamic `Any` values use json2's existing native
numeric types, so re-encoding normalizes number spelling and its default `f64`
numbers have the usual floating-point precision limits.

`strict: true` controls type conversion independently of the dialect: it still rejects
quoted numbers, non-optional `null` values and fixed arrays of the wrong length.
In both modes, decoding more elements than a fixed array can hold returns an error
that highlights the first excess element.
By default, missing trailing elements keep their initial values.
`encode_append` and `decode_reuse` accept the same JSON5 options as `encode` and
`decode_json5`.
JSON5 encoding releases temporary map keys. Decoded strings own their text, and decoding releases
its UTF-8 scratch buffers.

### Migrating from x.json5

The `x.json5` module has been removed. Import `json2`. Call `decode_json5` instead
of `decode`, and add `json5: true` to `encode`, `parse`, `parse_text`, `parse_file`
and `decode_file` calls.
Replace `encode_with_opts` with `encode` and use `EncoderOptions`: `indent` becomes
`prettify: true, indent_string: ...`. Replace `@[json5: 'name']` with `@[json: 'name']`.

Use `to_json` for custom encoding and `from_json_string`, `from_json_number`,
`from_json_boolean` or `from_json_null` for scalar decoding. A `from_json(value Any)`
method decodes a whole value. Number hooks receive the original JSON5 literal,
including hexadecimal spelling. String hooks follow json2's convention: escaped
JSON string content without its quotes. Custom encoders return text verbatim.
For JSON5, `@[raw]` fields contain normalized text: comments and trailing commas
are removed, keys and strings use JSON quoting, and number literals retain their spelling.

`parse` returns `json2.Any`; use `str()` and `as_array()` instead of `string()` and
`array()`. `parse_text` returns a `Doc` with `value`, `value_opt`, `get`, `decode` and
`reflect`. `get` distinguishes missing paths (`none`) from explicit `null` values.
`value`, `value_opt`, `get`, and `to_any` borrow the document receiver, so the
document remains usable after these calls in ownership mode.
`decode_any` converts a dynamic tree with the same options as `decode`.
`Doc.decode` keeps the options used to parse the document. `Doc.reflect` leaves
missing or incompatible fields at their defaults.

Use `encode(text)` instead of `quote_string(text)`. To reindent a document, decode
or parse it and call `encode(value, prettify: true, indent_string: '  ')`.
For iterative JSON5 scanning, use `new_json5_scanner`; its tokens are `Json5Token`
with `Json5TokenKind` and `Json5Pos` source positions. String and identifier literals
contain their decoded values; `length` preserves the original token's byte length.

## Usage

#### encode_append[T]

`encode_append(value, mut destination, options)` appends JSON bytes to a caller-owned
`[]u8`, preserving its prefix and reusing capacity. Call `destination.clear()` before
encoding to replace its contents. It accepts the same options and values as `encode`.
The destination must have exclusive access during the call, and the value being encoded
must not refer to its storage. Finish consuming the bytes before clearing or changing them.
Use separate buffers for concurrent workers.

#### encode[T]

```v
import json2
import time

struct Person {
mut:
	name     string
	age      ?int = 20
	birthday time.Time
	deathday ?time.Time
}

fn main() {
	mut person := Person{
		name:     'Bob'
		birthday: time.now()
	}
	person_json := json2.encode[Person](person)
	// person_json == {"name": "Bob", "age": 20, "birthday": "2022-03-11T13:54:25.000Z"}
}
```

Struct fields are encoded under their names or `@[json: '...']` keys, including fields
named after builtin types such as `i64` and `string`. Embedded structs contribute their fields.

Enums encode as strings by default. Use `@[json_as_number]` on an enum to emit
its integer value instead. Aliases of that enum also use its numeric representation.

Integer encoding preserves the width of the input type, including `int` and its aliases.
An `int` is not narrowed to `i32` when written as a value, struct field, or collection element.

Floats use decimal notation for zero and magnitudes from `1e-6` (inclusive) to
`1e21` (exclusive), and scientific notation outside that range, matching Go's
`encoding/json`. Exponents omit leading zeros, for example `1e-7`.

Use `@[omitempty]` to omit empty struct fields. For boolean fields, including optional
booleans, `false` is empty and `true` is encoded. `@[omitempty]` only affects encoding:
`decode` still assigns an explicit empty value such as `0` or `""` from the input.

Maps encode with keys sorted lexically by their string representation, before JSON
escaping. Integer keys therefore place `"10"` before `"2"`. This applies to nested
maps and maps held in `Any`, and to compact, pretty, and appended output.

#### decode[T]

For standard JSON, `decode`, `decode_standard` and `decode_reuse` require one top-level value.
Only whitespace may follow it. For example, `null` is valid and `null]` returns a syntax error.

`decode_standard[T](text, options)` decodes standard JSON without generating a JSON5
decoder for `T`. Use it for HTTP APIs, protocol messages and other standard JSON input
to reduce generated code. It keeps the same lenient defaults and `strict: true` type
conversion as `decode`. It always rejects JSON5 syntax, even if `options.json5` is true.
`decode[T](text, options)` also parses only standard JSON and ignores `options.json5`;
call `decode_json5[T](text, options)` for JSON5 input. `decode_json5` accepts the same
target types and `strict` conversion as `decode`.

```v
import json2

struct User {
	name string
}

fn main() {
	user := json2.decode_standard[User]('{"name":"V"}')!
	println(user.name)
}
```

`decode_reuse[T](text, mut buffer, options)` accepts a `DecodeBuffer` and retains its
token storage for the next call. It uses the same validation and decoding rules as
`decode`. Results stay valid across reuse and errors; the buffer stores neither input
strings nor decoded values. Each concurrent or reentrant call needs its own buffer.
Create each independent buffer with `DecodeBuffer{}`. Do not copy a buffer after
decoding has retained storage in it, including after an error: copies share that storage.
Capacity follows the largest token count seen, so limit input sizes when appropriate.
With garbage collection, assigning `DecodeBuffer{}` releases the retained allocation
for collection when it is no longer needed.

Struct field renaming attributes are also honored when compiling with `-autofree`.

Floating-point values outside the target type's finite range return a decoding error.
The overflow check also applies with C finite-math flags, such as `-cflags '-ffast-math'`.
This also applies to numbers inside `json2.Any`, collections, and struct fields, and to
quoted numeric strings accepted in default mode. Finite subnormal values remain valid;
values too small to represent may round to zero.

JSON object keys are decoded to the target map key type, including signed and unsigned
integer keys. Nested maps and maps stored in struct fields follow the same conversion.
Enum map keys, including enum type aliases, use member names as written by `encode`.
Member `@[json: ...]` attributes do not rename map keys. Unknown member names return
a decoding error.
Flag-enum keys, including aliases, also accept their encoded form, such as
`Permission{.read | .write}` or `Permission{}` for zero, so maps with flag keys
round-trip through JSON.

The target type keeps its declaring module. A program's own sum type named `Any`
is distinct from `json2.Any`, including through nested dynamic arrays, fixed arrays,
and maps such as `json2.decode[[][2]Any](text)`.

Every nested value requires its enclosing array's or object's closing delimiter.
Truncated containers such as `[0` or `{"key": 123` return an end-delimiter error,
including when a complete nested value consumes the final byte of the input.

```v
import json2
import time

struct Person {
mut:
	name     string
	age      ?int = 20
	birthday time.Time
	deathday ?time.Time
}

fn main() {
	resp := '{"name": "Bob", "age": 20, "birthday": "${time.now()}"}'
	person := json2.decode[Person](resp)!
	// struct Person {
	//    mut:
	//        name "Bob"
	//        age  20
	//        birthday "2022-03-11 13:54:25"
	//       deathday "2022-03-11 13:54:25"
	// }
}
```

decode[T] is smart and can auto-convert the types of struct fields - this means
examples below will have the same result

Embedded struct fields are decoded from the surrounding object, including reference fields.

Decoding a pointer allocates an initialized value. Nested arrays keep their element types,
and omitted struct fields retain their declared defaults, as for value fields.

```v ignore
json2.decode[Person]('{"name": "Bob", "age": 20, "birthday": "2022-03-11T13:54:25.000Z"}')!
json2.decode[Person]('{"name": "Bob", "age": 20, "birthday": "2022-03-11 13:54:25.000"}')!
json2.decode[Person]('{"name": "Bob", "age": "20", "birthday": 1647006865}')!
json2.decode[Person]('{"name": "Bob", "age": "20", "birthday": "1647006865"}}')!
```

#### Raw JSON fields

A `string` or `?string` field marked `@[raw]` holds a complete JSON value. The encoder writes
nonempty text verbatim, without validation or escaping. For example, use `'"hello"'` for a JSON
string and `'{"n":1}'` for an object. Use an ordinary string field for untrusted plain text.

An empty V string encodes as `""`. An absent optional field follows the usual omission rules.
Add `@[json_null]` to write an absent field as `null`.

#### raw decode

```v
import json2
import net.http

fn main() {
	resp := http.get('https://reqres.in/api/products/1')!

	// This returns an Any type
	raw_product := json2.decode[json2.Any](resp.body)!
}
```

#### iterative token scanning

`json2` now exposes low-level scanners that let you process JSON token by
token instead of materializing the whole tree first.

Use `new_scanner()` for in-memory strings:

```v
import json2

fn main() {
	mut scanner := json2.new_scanner('{"items":[1,2,3]}')
	for {
		token := scanner.next()!
		if token.is_eof() {
			break
		}
		println('${token.kind}: ${token.literal()}')
	}
}
```

Use `new_reader_scanner()` to stream tokens from a file or any `io.Reader`:

```v
import os
import json2

fn main() {
	mut file := os.open('huge.json')!
	defer {
		file.close()
	}

	mut scanner := json2.new_reader_scanner(reader: file)
	defer {
		scanner.free()
	}

	for {
		token := scanner.next()!
		if token.is_eof() {
			break
		}
		if token.kind == .str && token.literal() == 'id' {
			println('found an id key')
		}
	}
}
```

#### Casting `Any` type / Navigating

```v
import json2
import net.http

fn main() {
	resp := http.get('https://reqres.in/api/products/1')!

	raw_product := json2.decode[json2.Any](resp.body)!

	product := raw_product.as_map()
	// Indexing a map of `Any` values needs an `or {}` block for a missing key.
	data := (product['data'] or { json2.null }).as_map()

	id := (data['id'] or { json2.null }).int() // 1
	name := (data['name'] or { json2.null }).str() // cerulean
	year := (data['year'] or { json2.null }).int() // 2000
}
```

#### Constructing an `Any` type

```v
import json2

fn main() {
	mut me := map[string]json2.Any{}
	me['name'] = 'Bob'
	me['age'] = 18

	mut arr := []json2.Any{}
	arr << 'rock'
	arr << 'papers'
	arr << json2.null
	arr << 12

	me['interests'] = arr

	mut pets := map[string]json2.Any{}
	pets['Sam'] = 'Maltese Shitzu'
	me['pets'] = pets

	// Stringify to JSON
	println(me.str())
	//{
	//   "name":"Bob",
	//   "age":18,
	//   "interests":["rock","papers","scissors",null,12],
	//   "pets":{"Sam":"Maltese"}
	//}
}
```

### Null Values

`json2` has a separate `Null` type for differentiating an undefined value and a null value.
To verify that the field you're accessing is a `Null`, use `[typ] is json2.Null`.

`json2.Null` also encodes as `null` inside a user sum type, without a `_type` tag.
Decoding `null` into a sum type containing `json2.Null` selects that variant. An unset
optional struct field is omitted, while a field set to a sum type's `Null` variant
is included as `null`:

```v
import json2

type NullOrText = json2.Null | string

struct Patch {
	name ?NullOrText
	nick ?NullOrText
	bio  ?NullOrText
}

assert json2.encode(Patch{
	name: NullOrText(json2.null)
	nick: NullOrText('x')
}) == '{"name":null,"nick":"x"}'
assert json2.decode[NullOrText]('null')! is json2.Null
```

```v ignore
fn (mut p Person) from_json(f json2.Any) {
    obj := f.as_map()
    if obj['age'] is json2.Null {
        // use a default value
        p.age = 10
    }
}
```

## Casting a value to an incompatible type

`json2` provides methods for turning `Any` types into usable types.
The following list shows the possible outputs when casting a value to an incompatible type.

1. Casting non-array values with `as_array()` will return an array with the value as the content.
2. Casting non-map values as map (`as_map()`) will return a map with the value as the content.
3. Casting non-string values to string (`str()`) will return the
   JSON string representation of the value.
4. Casting non-numeric values to int/float (`int()`/`i64()`/`f32()`/`f64()`) will return zero.

## Decoding errors

Error previews begin within the line containing the failing position. Tabs expand
the displayed column count without expanding byte offsets into the input string.

## Encoding using string builder instead of []u8

To be more performant, `json2`, in PR 20052, decided to use buffers directly instead of Writers.
If you want to use Writers you can follow the steps below:

```v ignore
mut sb := strings.new_builder(64)
mut buffer := []u8{}

json2.encode_value(<some value to be encoded here>, mut buffer)!

sb.write(buffer)!

unsafe { buffer.free() }
```

`Scanner` and `ReaderScanner` join adjacent high/low UTF-16 `\uXXXX` escapes into one
Unicode scalar value. An unpaired surrogate escape yields U+FFFD; malformed escapes
still report an error. These scanner rules are separate from `json2.decode`.
