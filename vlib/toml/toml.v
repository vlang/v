// Copyright (c) 2021 Lars Pontoppidan. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module toml

import toml.ast
import toml.input
import toml.scanner
import toml.parser
import strconv
import time

// Null is used in sumtype checks as a "default" value when nothing else is possible.
pub struct Null {
}

// decode decodes a TOML `string` into the target type `T`.
// If `T` has a custom `.from_toml()` method, it will be used instead of the default.
pub fn decode[T](toml_txt string) !T {
	doc := parse_text(toml_txt)!
	return decode_with[T](doc.to_any())
}

fn decode_with[T](doc Any) !T {
	mut typ := T{}
	$for method in T.methods {
		$if method.name == 'from_toml' {
			typ.$method(doc)
			return typ
		}
	}
	$if T !is $struct {
		return error('toml.decode: expected struct, found ${T.name}')
	}
	decode_struct[T](doc, mut typ)
	return typ
}

// A field tag is a single table key, even when it contains dots or brackets.
fn field_value(doc Any, name string) Any {
	if doc is map[string]Any {
		return doc[name] or { null }
	}
	return null
}

fn decode_struct[T](doc Any, mut typ T) {
	$for field in T.fields {
		mut field_name := field.name
		mut skip := false
		for attr in field.attributes {
			if attr.name == 'skip' {
				skip = true
				break
			}
			if attr.name == 'toml' && attr.has_arg && attr.arg != '' {
				field_name = attr.arg
			}
		}
		$if field.is_embed && field.typ !is DateTime && field.typ !is Date && field.typ !is Time && field.typ !is time.Time {
			// Embedding is a V concept, TOML has no equivalent: the fields of an
			// embedded struct live at the same level as the fields of the embedding
			// struct. A table named after the embedded field is accepted as well,
			// and takes precedence when present. Embedded `DateTime`, `Date`, `Time`
			// and `time.Time` are TOML scalars, so they are decoded below like other fields.
			if !skip {
				mut embedded := typ.$(field.name)
				value := field_value(doc, field_name)
				if value is map[string]Any {
					decode_struct(value, mut embedded)
				} else {
					decode_struct(doc, mut embedded)
				}
				typ.$(field.name) = embedded
			}
		} $else {
			value := field_value(doc, field_name)
			// only set the field's value when value != null and !skip, else field got it's default value
			if !skip && value != null {
				$if field.typ is $option {
					// Checked before `is_enum`: an `?SomeEnum` field reports
					// `is_enum` too, and the bare enum branch would assign a
					// plain `int` into the Option.
					decode_option(mut typ.$(field.name), value)
					typ.$(field.name) = decode_option_array(typ.$(field.name), value)
				} $else $if field.is_enum {
					typ.$(field.name) = value.int()
				} $else $if field.typ is string {
					typ.$(field.name) = value.string()
				} $else $if field.typ is bool {
					typ.$(field.name) = value.bool()
				} $else $if field.typ is int {
					n, ok := to_wide_int[int](value)
					if ok { typ.$(field.name) = n }
				} $else $if field.typ is i64 {
					n, ok := to_wide_int[i64](value)
					if ok { typ.$(field.name) = n }
				} $else $if field.typ is u64 {
					n, ok := to_wide_int[u64](value)
					if ok { typ.$(field.name) = n }
				} $else $if field.typ is u8 {
					n, ok := to_narrow_int[u8](value)
					if ok {
						typ.$(field.name) = n
					}
				} $else $if field.typ is u16 {
					n, ok := to_narrow_int[u16](value)
					if ok {
						typ.$(field.name) = n
					}
				} $else $if field.typ is u32 {
					n, ok := to_narrow_int[u32](value)
					if ok {
						typ.$(field.name) = n
					}
				} $else $if field.typ is i8 {
					n, ok := to_narrow_int[i8](value)
					if ok {
						typ.$(field.name) = n
					}
				} $else $if field.typ is i16 {
					n, ok := to_narrow_int[i16](value)
					if ok {
						typ.$(field.name) = n
					}
				} $else $if field.typ is i32 {
					n, ok := to_narrow_int[i32](value)
					if ok {
						typ.$(field.name) = n
					}
				} $else $if field.typ is f32 {
					typ.$(field.name) = value.f32()
				} $else $if field.typ is f64 {
					typ.$(field.name) = value.f64()
				} $else $if field.typ is DateTime {
					typ.$(field.name) = value.datetime()
				} $else $if field.typ is Date {
					typ.$(field.name) = value.date()
				} $else $if field.typ is Time {
					typ.$(field.name) = value.time()
				} $else $if field.typ is time.Time {
					if t := to_native_time(value) {
						typ.$(field.name) = t
					}
				} $else $if field.typ is Any {
					typ.$(field.name) = value
				} $else $if field.is_array {
					typ.$(field.name) = decode_array(typ.$(field.name), value.array())
				} $else $if field.is_map {
					typ.$(field.name) = decode_map(typ.$(field.name), value.as_map())
				} $else $if field.is_struct {
					mut s := typ.$(field.name)
					decode_struct(value, mut s)
					typ.$(field.name) = s
				}
			}
		}
	}
}

// decode_option fills `val` from `value`. It mirrors the conversions
// `decode_struct` applies to a plain field of the same type, so that `a = 5`
// fills a `?int` instead of being ignored. An array payload is decoded by
// `decode_option_array`.
fn decode_option[T](mut val ?T, value Any) {
	$if T is string {
		val = value.string()
	} $else $if T is bool {
		val = value.bool()
	} $else $if T is int {
		n, ok := to_wide_int[int](value)
		if ok { val = n }
	} $else $if T is i64 {
		n, ok := to_wide_int[i64](value)
		if ok { val = n }
	} $else $if T is u64 {
		n, ok := to_wide_int[u64](value)
		if ok { val = n }
	} $else $if T is u8 {
		n, ok := to_narrow_int[u8](value)
		if ok {
			val = n
		}
	} $else $if T is u16 {
		n, ok := to_narrow_int[u16](value)
		if ok {
			val = n
		}
	} $else $if T is u32 {
		n, ok := to_narrow_int[u32](value)
		if ok {
			val = n
		}
	} $else $if T is i8 {
		n, ok := to_narrow_int[i8](value)
		if ok {
			val = n
		}
	} $else $if T is i16 {
		n, ok := to_narrow_int[i16](value)
		if ok {
			val = n
		}
	} $else $if T is i32 {
		n, ok := to_narrow_int[i32](value)
		if ok {
			val = n
		}
	} $else $if T is f32 {
		val = value.f32()
	} $else $if T is f64 {
		val = value.f64()
	} $else $if T is DateTime {
		val = value.datetime()
	} $else $if T is Date {
		val = value.date()
	} $else $if T is Time {
		val = value.time()
	} $else $if T is time.Time {
		if t := to_native_time(value) {
			val = t
		}
	} $else $if T is Any {
		val = value
	} $else $if T is $enum {
		val = unsafe { T(value.int()) }
	} $else $if T is $struct {
		mut inner := val or { T{} }
		decode_struct(value, mut inner)
		val = inner
	}
}

// decode_option_array returns `current` with an array payload replaced by the
// array decoded from `value`; other payloads are returned unchanged. It returns
// the option instead of assigning a `mut ?T` parameter, which is not lowered
// for every array instance (an array of structs crashed).
fn decode_option_array[T](current ?T, value Any) ?T {
	$if T is $array {
		mut arr := T{}
		decode_array_element(mut arr, value.array())
		return arr
	}
	return current
}

// to_native_time converts a TOML date-time to a `time.Time`. Other values do not
// fit the type.
fn to_native_time(value Any) ?time.Time {
	if value is DateTime {
		return time.parse_rfc3339(value.datetime) or { return none }
	}
	return none
}

// to_narrow_int converts `value` to the narrow integer type `T` and reports
// whether `value` holds an integer that `T` can represent. V integer conversions
// are unchecked (`u8(300)` silently wraps to 44), so values outside the range of
// `T` are rejected instead of converted.
fn to_narrow_int[T](value Any) (T, bool) {
	n := any_to_checked_i64(value) or { return T(0), false }
	$if T is u8 {
		if n >= 0 && n <= 255 {
			return T(n), true
		}
	} $else $if T is u16 {
		if n >= 0 && n <= 65535 {
			return T(n), true
		}
	} $else $if T is u32 {
		if n >= 0 && n <= 4294967295 {
			return T(n), true
		}
	} $else $if T is i8 {
		if n >= -128 && n <= 127 {
			return T(n), true
		}
	} $else $if T is i16 {
		if n >= -32768 && n <= 32767 {
			return T(n), true
		}
	} $else $if T is i32 {
		if n >= -2147483648 && n <= 2147483647 {
			return T(n), true
		}
	}
	return T(0), false
}

// any_to_checked_i64 returns the integer held by `value`. Unlike `Any.i64()`, it
// does not turn unsupported values into 0: floats, booleans, tables, arrays and
// dates are rejected. Decimal strings are parsed, because older versions of
// `encode` wrote narrow integers as quoted strings (`port = "8080"`).
fn any_to_checked_i64(value Any) ?i64 {
	match value {
		i64 {
			return value
		}
		int {
			return i64(value)
		}
		u64 {
			if value > u64(9223372036854775807) { return none }
			return i64(value)
		}
		string {
			if value == '' || value.contains_u8(`_`) {
				return none
			}
			return strconv.common_parse_int(value, 10, 64, true, true) or { return none }
		}
		else {
			return none
		}
	}
}

// to_wide_int applies the narrow-integer range policy to platform and 64-bit
// integers. Decimal strings remain compatible with older encoded values.
fn to_wide_int[T](value Any) (T, bool) {
	$if T is u64 {
		match value {
			u64 { return T(value), true }
			int, i64 {
				if value >= 0 { return T(value), true }
			}
			string {
				if value.contains_u8(`_`) { return T(0), false }
				if value.starts_with('-') {
					n := any_to_checked_i64(value) or { return T(0), false }
					return T(0), n == 0
				}
				text := if value.starts_with('+') { value[1..] } else { value }
				n := strconv.common_parse_uint(text, 10, 64, true, true) or { return T(0), false }
				return T(n), true
			}
			else {}
		}
		return T(0), false
	} $else {
		n := any_to_checked_i64(value) or { return T(0), false }
		if sizeof(T) == 4 && (n < -2147483648 || n > 2147483647) {
			return T(0), false
		}
		return T(n), true
	}
}

fn decode_wide_int_array[T](values []Any) []T {
	mut result := []T{cap: values.len}
	for value in values {
		n, ok := to_wide_int[T](value)
		if ok { result << n }
	}
	return result
}

// decode_narrow_int_array decodes `values` into a `[]T` of narrow integers,
// skipping the values that `T` cannot represent.
fn decode_narrow_int_array[T](values []Any) []T {
	mut arr := []T{cap: values.len}
	for value in values {
		n, ok := to_narrow_int[T](value)
		if ok {
			arr << n
		}
	}
	return arr
}

// enum_payload_int returns the number stored in `value` when `value` is a TOML
// integer, and none otherwise. `Any.int()` coerces booleans and floats and
// folds every other value to 0, so using it here would turn a mismatched
// element into an arbitrary enum member instead of skipping it.
fn enum_payload_int(value Any) ?int {
	return match value {
		int { int(value) }
		i64 { int(i64(value)) }
		else { none }
	}
}

// decode_enum_array decodes `values` into a `[]T` of enums. Enum values are
// stored as their number in TOML, like they are for a plain enum field. An
// element that is not an integer does not fit the element type and is skipped.
fn decode_enum_array[T](values []Any) []T {
	mut arr := []T{cap: values.len}
	for value in values {
		if n := enum_payload_int(value) {
			arr << unsafe { T(n) }
		}
	}
	return arr
}

// decode_array_element decodes the array `values` into the array `val`. The
// element type is taken from `val`, which is what makes an array of arrays
// decodable. Callers check that the source is an array, so that the scalar and
// table wrapping of `Any.array()` cannot be reached from here.
fn decode_array_element[T](mut val T, values []Any) {
	$if T is $array {
		val = decode_array(val, values)
	}
}

fn decode_array[T](current []T, values []Any) []T {
	$if T is string {
		return values.map(it.string())
	} $else $if T is bool {
		return values.map(it.bool())
	} $else $if T is int || T is i64 || T is u64 {
		return decode_wide_int_array[T](values)
	} $else $if T is u8 || T is u16 || T is u32 || T is i8 || T is i16 || T is i32 {
		return decode_narrow_int_array[T](values)
	} $else $if T is f32 {
		return values.map(it.f32())
	} $else $if T is f64 {
		return values.map(it.f64())
	} $else $if T is DateTime {
		return values.map(it.datetime())
	} $else $if T is Date {
		return values.map(it.date())
	} $else $if T is Time {
		return values.map(it.time())
	} $else $if T is time.Time {
		mut times := []T{cap: values.len}
		for value in values {
			if t := to_native_time(value) {
				times << t
			}
		}
		return times
	} $else $if T is Any {
		return values
	} $else $if T is $enum {
		return decode_enum_array[T](values)
	} $else $if T is $map {
		mut arr := []T{cap: values.len}
		for value in values {
			if value is map[string]Any {
				arr << decode_map(T{}, value)
			}
		}
		return arr
	} $else $if T is $array {
		mut arr := []T{cap: values.len}
		for value in values {
			// `Any.array()` wraps a scalar in a singleton array and turns a table
			// into its values, so the source shape is checked here instead.
			if value is []Any {
				mut item := T{}
				decode_array_element[T](mut item, value)
				arr << item
			}
		}
		return arr
	} $else $if T is $struct {
		mut decoded := []T{cap: values.len}
		for value in values {
			if value is map[string]Any {
				mut item := T{}
				decode_struct(value, mut item)
				decoded << item
			}
		}
		return decoded
	} $else {
		return current
	}
}

// decode_map preserves the actual key type rather than treating every map as
// a string-keyed map. Invalid keys are skipped like invalid narrow values.
fn decode_map[K, T](current map[K]T, values map[string]Any) map[K]T {
	mut decoded := map[K]T{}
	for key_string, value in values {
		key := decode_map_key[K](key_string) or { continue }
		$if T is string {
			decoded[key] = value.string()
		} $else $if T is bool {
			decoded[key] = value.bool()
		} $else $if T is int || T is i64 || T is u64 {
			n, ok := to_wide_int[T](value)
			if ok { decoded[key] = n }
		} $else $if T is u8 || T is u16 || T is u32 || T is i8 || T is i16 || T is i32 {
			n, ok := to_narrow_int[T](value)
			if ok { decoded[key] = n }
		} $else $if T is f32 {
			decoded[key] = value.f32()
		} $else $if T is f64 {
			decoded[key] = value.f64()
		} $else $if T is DateTime {
			decoded[key] = value.datetime()
		} $else $if T is Date {
			decoded[key] = value.date()
		} $else $if T is Time {
			decoded[key] = value.time()
		} $else $if T is time.Time {
			if t := to_native_time(value) {
				decoded[key] = t
			}
		} $else $if T is Any {
			decoded[key] = value
		} $else $if T is $enum {
			// A value that is not an integer does not fit the element type, so the
			// key is left out rather than folded into an arbitrary enum member.
			if n := enum_payload_int(value) {
				decoded[key] = unsafe { T(n) }
			}
		} $else $if T is $map {
			if value is map[string]Any {
				mut item := decode_map(T{}, value)
				decoded[key] = item.move()
			}
		} $else $if T is $array {
			// See the matching branch in `decode_array`: a scalar or a table is
			// not an array element.
			if value is []Any {
				mut item := T{}
				decode_array_element[T](mut item, value)
				decoded[key] = item
			}
		} $else $if T is $struct {
			if value is map[string]Any {
				mut item := T{}
				decode_struct(value, mut item)
				decoded[key] = item
			}
		} $else {
			return current
		}
	}
	$if T is string || T is bool || T is int || T is i64 || T is u64 || T is u8 || T is u16 || T is u32 || T is i8 || T is i16 || T is i32 || T is f32 || T is f64 || T is Any || T is $enum || T is $array || T is $struct || T is $map {
		return decoded
	} $else {
		return current
	}
}

fn decode_map_key[K](text string) ?K {
	$if K is string {
		return K(text)
	} $else $if K is bool {
		if text == 'true' { return K(true) }
		if text == 'false' { return K(false) }
		return none
	} $else $if K is i128 || K is u128 {
		$compile_error('toml.decode: integer map keys wider than 64 bits are not supported')
	} $else $if K is $int {
		// Check the complete decimal spelling before parsing: strconv accepts an
		// empty string as zero, and unchecked casts can truncate large integers.
		start := if text.starts_with('-') || text.starts_with('+') { 1 } else { 0 }
		if text.len <= start { return none }
		for digit in text[start..].bytes() {
			if digit < `0` || digit > `9` { return none }
		}
		$if K is u8 || K is u16 || K is u32 || K is u64 || K is uint {
			if text.starts_with('-') { return none }
			unsigned_text := if text.starts_with('+') { text[1..] } else { text }
			n := strconv.common_parse_uint(unsigned_text, 10, int(sizeof(K) * 8), true, true) or { return none }
			return K(n)
		} $else {
			n := strconv.common_parse_int(text, 10, int(sizeof(K) * 8), true, true) or { return none }
			return K(n)
		}
	} $else {
		$compile_error('toml.decode: map keys must be strings, booleans, or integers')
	}
	return none
}

// encode encodes the type `T` into a TOML string.
// If `T` has a custom `.to_toml()` method, it will be used instead of the default.
pub fn encode[T](typ T) string {
	$if T is $struct {
		$for method in T.methods {
			$if method.name == 'to_toml' {
				return typ.$method()
			}
		}
		mp := encode_struct[T](typ)
		return mp.to_toml()
	} $else {
		$compile_error('Currently only type `struct` is supported for `T` to encode as TOML')
	}
	return ''
}

// get_option_payload unwraps an Option<T> known to be `Some`. Its signature
// exists so that V's generic inferrer picks up the inner T at the comptime call
// site, which is how `decode_option` reads a field's payload type.
fn get_option_payload[T](val ?T) T {
	return val or { T{} }
}

// is_empty_temporal returns whether `value` is a date or time without text,
// which has no TOML representation.
fn is_empty_temporal(value Any) bool {
	return match value {
		DateTime, Date, Time { value.str() == '' }
		else { false }
	}
}

fn put_encoded_field(mut fields map[string]Any, key string, value Any) {
	if !is_empty_temporal(value) {
		fields[key] = value
	}
}

fn encode_struct[T](typ T) map[string]Any {
	mut mp := map[string]Any{}
	$for field in T.fields {
		mut skip := false
		mut field_name := field.name
		for attr in field.attributes {
			if attr.name == 'skip' {
				skip = true
				break
			}
			if attr.name == 'toml' && attr.has_arg && attr.arg != '' {
				field_name = attr.arg
			}
		}
		if !skip {
			$if field.is_embed {
				// Embedding is a V concept, TOML has no equivalent, so the fields of an
				// embedded struct are flattened into the encoding struct's table. Fields
				// of the embedding struct shadow same-named embedded fields.
				embedded_any := to_any(typ.$(field.name))
				if embedded_any is map[string]Any {
					for key, value in embedded_any {
						if key !in mp {
							mp[key] = value
						}
					}
				} else {
					// Scalar embeds (`DateTime`, `Date`, `Time`) and embedded types with a
					// custom `to_toml` method are kept as one value under the field name.
					put_encoded_field(mut mp, field_name, embedded_any)
				}
			} $else $if field.typ is $option {
				// TOML has no null, so a `none` field is left out of the table.
				opt_value := typ.$(field.name)
				if opt_value != none {
					put_encoded_field(mut mp, field_name, to_any(get_option_payload(opt_value)))
				}
			} $else {
				put_encoded_field(mut mp, field_name, to_any(typ.$(field.name)))
			}
		}
	}
	return mp
}

fn voidptr_to_toml_string[T](value T) string {
	ptr := unsafe { voidptr(&value) }
	return unsafe { '0x${ptr_str(*(&voidptr(ptr)))}' }
}

fn to_any[T](value T) Any {
	$if T is time.Time {
		stamp := value.format_rfc3339_nano()
		return Any(DateTime{stamp.replace('.000000000Z', 'Z')})
	} $else $if T is $enum {
		return Any(int(value))
	} $else $if T is Date {
		return Any(value)
	} $else $if T is Time {
		return Any(value)
	} $else $if T is Null {
		return Any(value)
	} $else $if T is bool {
		return Any(value)
	} $else $if T is f32 {
		return Any(value)
	} $else $if T is f64 {
		return Any(value)
	} $else $if T is i64 {
		return Any(value)
	} $else $if T is int {
		return Any(value)
	} $else $if T is u64 {
		return Any(value)
	} $else $if T is u8 || T is u16 || T is u32 || T is i8 || T is i16 || T is i32 {
		// `Any` has no narrow integer variant, so these are widened to `i64`, which
		// represents all of their values.
		return Any(i64(value))
	} $else $if T is DateTime {
		return Any(value)
	} $else $if T is Any {
		return value
	} $else $if T is $struct {
		$for method in T.methods {
			$if method.name == 'to_toml' {
				return Any(value.$method())
			}
		}
		return encode_struct(value)
	} $else $if T is $array {
		mut arr := []Any{cap: value.len}
		for v in value {
			element := to_any(v)
			if !is_empty_temporal(element) {
				arr << element
			}
		}
		return arr
	} $else $if T is $map {
		mut mmap := map[string]Any{}
		for key, val in value {
			put_encoded_field(mut mmap, '${key}', to_any(val))
		}
		return mmap
	} $else {
		if typeof(value).name == 'voidptr' {
			return Any(voidptr_to_toml_string(value))
		}
		return Any('${value}')
	}
}

// DateTime is the representation of an RFC 3339 datetime string.
pub struct DateTime {
pub:
	datetime string
}

// str returns the RFC 3339 string representation of the datetime.
pub fn (dt DateTime) str() string {
	return dt.datetime
}

// Date is the representation of an RFC 3339 date-only string.
pub struct Date {
pub:
	date string
}

// str returns the RFC 3339 date-only string representation.
pub fn (d Date) str() string {
	return d.date
}

// Time is the representation of an RFC 3339 time-only string.
pub struct Time {
pub:
	time string
}

// str returns the RFC 3339 time-only string representation.
pub fn (t Time) str() string {
	return t.time
}

// Config is used to configure the toml parser.
// Only one of the fields `text` or `file_path`, is allowed to be set at time of configuration.
pub struct Config {
pub:
	text           string // TOML text
	file_path      string // '/path/to/file.toml'
	parse_comments bool
}

// parse_file parses the TOML file in `path`.
// Input nested deeper than 1024 array/inline-table levels errors.
pub fn parse_file(path string) !Doc {
	input_config := input.Config{
		file_path: path
	}
	scanner_config := scanner.Config{
		input: input_config
	}
	parser_config := parser.Config{
		scanner: scanner.new_scanner(scanner_config)!
	}
	mut p := parser.new_parser(parser_config)
	return parsed_doc(p.parse()!)
}

// parse_text parses the TOML document provided in `text`.
// Input nested deeper than 1024 array/inline-table levels errors.
pub fn parse_text(text string) !Doc {
	input_config := input.Config{
		text: text
	}
	scanner_config := scanner.Config{
		input: input_config
	}
	parser_config := parser.Config{
		scanner: scanner.new_scanner(scanner_config)!
	}
	mut p := parser.new_parser(parser_config)
	return parsed_doc(p.parse()!)
}

// parse_dotted_key converts `key` string to an array of strings.
// parse_dotted_key preserves strings delimited by both `"` and `'`, including empty ones.
pub fn parse_dotted_key(key string) ![]string {
	parts := parse_key_parts(key) or { return error('${@FN}: ${err}') }
	return parts.map(it.name)
}

// A quoted name can contain brackets that would otherwise select an array element.
struct KeyPart {
	name   string
	quoted bool
}

fn parse_key_parts(key string) ![]KeyPart {
	mut out := []KeyPart{}
	mut buf := ''
	mut in_string := false
	mut delim := u8(` `)
	for ch in key {
		if ch in [`"`, `'`] && (!in_string || ch == delim) {
			if !in_string {
				delim = ch
			}
			in_string = !in_string
			if !in_string {
				// Quoted names are kept as they are: `""` and `" "` are valid TOML keys.
				out << KeyPart{ name: buf, quoted: true }
				buf = ''
				delim = ` `
			}
			continue
		}
		buf += ch.ascii_str()
		if !in_string && ch == `.` {
			if buf != '' && buf != ' ' {
				buf = buf[..buf.len - 1]
				if buf != '' && buf != ' ' {
					out << KeyPart{ name: buf }
				}
			}
			buf = ''
			continue
		}
	}
	if buf != '' && buf != ' ' {
		out << KeyPart{ name: buf }
	}
	if in_string {
		return error('could not parse key, missing closing string delimiter `${delim.ascii_str()}`')
	}
	return out
}

// parse_array_key returns the name length and any consecutive decimal indices.
fn parse_array_key(key KeyPart) ?(int, []int) {
	if key.quoted {
		return key.name.len, []int{}
	}
	name := key.name
	start := name.index('[') or { return name.len, []int{} }
	mut indices := []int{}
	mut pos := start
	for pos < name.len {
		if name[pos] != `[` {
			return none
		}
		pos++
		digits := pos
		mut index := 0
		for pos < name.len && name[pos].is_digit() {
			digit := int(name[pos] - `0`)
			if index > (max_int - digit) / 10 {
				return none
			}
			index = index * 10 + digit
			pos++
		}
		if pos == digits || pos == name.len || name[pos] != `]` {
			return none
		}
		indices << index
		pos++
	}
	return start, indices
}

// decode converts the document to a struct using its from_toml method when present.
pub fn (d &Doc) decode[T]() !T {
	$if T !is $struct {
		return error('Doc.decode: expected struct, found ${T.name}')
	}
	return decode_with[T](d.to_any())
}

// to_any converts the `Doc` to toml.Any type.
pub fn (d &Doc) to_any() Any {
	return ast_to_any(d.ast.table)
}

// reflect returns `T` with `T.<field>`'s value set to the
// value of any 1st level TOML key by the same name.
pub fn (d &Doc) reflect[T]() T {
	return d.to_any().reflect[T]()
}

// value queries a value from the TOML document.
// `key` supports a small query syntax scheme:
// Maps can be queried in "dotted" form e.g. `a.b.c`.
// quoted keys are supported as `a."b.c"` or `a.'b.c'`.
// Arrays accept consecutive non-negative decimal indices, as in `a[0].b[1][2]`.
pub fn (d &Doc) value(key string) Any {
	key_split := parse_key_parts(key) or { return null }
	return d.value_(d.ast.table, key_split)
}

pub const null = Any(Null{})

// value_opt queries a value from the TOML document. Returns an error if the
// key is not valid or there is no value for the key.
pub fn (d &Doc) value_opt(key string) !Any {
	key_split := parse_key_parts(key) or { return error('invalid dotted key') }
	x := d.value_(d.ast.table, key_split)
	if x is Null {
		return error('no value for key')
	}
	return x
}

// value_ returns the value found at `key` in the map `values` as `Any` type.
fn (d &Doc) value_(value ast.Value, key []KeyPart) Any {
	if key.len == 0 {
		return null
	}
	name_len, indices := parse_array_key(key[0]) or { return null }
	mut ast_value := value
	if name_len > 0 || key[0].quoted {
		if value is map[string]ast.Value {
			ast_value = value[key[0].name[..name_len]] or { return null }
		} else {
			return null
		}
	}
	for index in indices {
		if ast_value is []ast.Value {
			ast_value = ast_value[index] or { return null }
		} else {
			return null
		}
	}
	if key.len <= 1 {
		return ast_to_any(ast_value)
	}
	match ast_value {
		map[string]ast.Value, []ast.Value {
			return d.value_(ast_value, key[1..])
		}
		else {
			return null
		}
	}
}

// ast_to_any converts `from` ast.Value to toml.Any value.
pub fn ast_to_any(value ast.Value) Any {
	match value {
		ast.Date {
			return Any(Date{value.text.clone()})
		}
		ast.Time {
			return Any(Time{value.text.clone()})
		}
		ast.DateTime {
			return Any(DateTime{value.text.clone()})
		}
		ast.Quoted {
			return Any(value.text.clone())
		}
		ast.Number {
			val_text := value.text
			if val_text in ['inf', '+inf', '-inf', 'nan', '+nan', '-nan'] {
				return Any(value.f64())
			}
			if !val_text.starts_with('0x')
				&& (val_text.contains('.') || val_text.contains_any('eE')) {
				return Any(value.f64())
			}
			if val_text.starts_with('-') {
				return Any(strconv.common_parse_int(val_text, 0, 64, true, true) or { return null })
			}
			unsigned := if val_text.starts_with('+') { val_text[1..] } else { val_text }
			n := strconv.parse_uint(unsigned, 0, 64) or { return null }
			if n > u64(9223372036854775807) { return Any(n) }
			return Any(i64(n))
		}
		ast.Bool {
			str := value.text
			if str == 'true' {
				return Any(true)
			}
			return Any(false)
		}
		map[string]ast.Value {
			mut am := map[string]Any{}
			am.reserve(u32(value.len))
			for k, v in value {
				converted := ast_to_any(v)
				am[k] = converted
			}
			return am
		}
		[]ast.Value {
			mut aa := []Any{cap: value.len}
			for val in value {
				converted := ast_to_any(val)
				aa << converted
			}
			return aa
		}
		else {
			return null
		}
	}

	return null
	// TODO: decide this
	// panic(@MOD + '.' + @STRUCT + '.' + @FN + ' can\'t convert "${value}"')
	// return Any('')
}
