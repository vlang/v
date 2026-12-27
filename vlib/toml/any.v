// Copyright (c) 2021 Lars Pontoppidan. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module toml

import strings

// is_empty_date_any reports whether `a` is an unset `DateTime`, `Date` or
// `Time`, i.e. one whose stored text is empty. Such a value cannot be
// written as valid TOML (`key = ` with no value), so callers skip it.
fn is_empty_date_any(a Any) bool {
	if a is Date {
		return a.str() == ''
	}
	if a is DateTime {
		return a.str() == ''
	}
	if a is Time {
		return a.str() == ''
	}
	return false
}

// escape_basic_string escapes a string for use in a TOML basic string:
// quotation marks, backslashes and control characters are emitted with
// their escape sequences, everything else passes through unchanged.
fn escape_basic_string(s string) string {
	mut sb := strings.new_builder(s.len)
	for c in s.bytes() {
		match c {
			`"` { sb.write_string('\\"') }
			`\\` { sb.write_string('\\\\') }
			`\b` { sb.write_string('\\b') }
			`\t` { sb.write_string('\\t') }
			`\n` { sb.write_string('\\n') }
			`\f` { sb.write_string('\\f') }
			`\r` { sb.write_string('\\r') }
			else {
				if c < 0x20 || c == 0x7f {
					sb.write_string('\\u00')
					sb.write_u8('0123456789ABCDEF'[c >> 4])
					sb.write_u8('0123456789ABCDEF'[c & 0xf])
				} else {
					sb.write_u8(c)
				}
			}
		}
	}
	return sb.str()
}

// Pretty much all the same builtin types as the `json2.Any` type plus `DateTime`,`Date`,`Time`
pub type Any = Date
	| DateTime
	| Null
	| Time
	| []Any
	| bool
	| f32
	| f64
	| i64
	| int
	| map[string]Any
	| string
	| u64

// string returns `Any` as a string.
pub fn (a Any) string() string {
	match a {
		// NOTE if `.clone()` is not used here:
		// string { return a as string }
		// ... certain call-patterns to this function will cause a memory corruption.
		// See `tests/toml_memory_corruption_test.v` for a matching regression test.
		string { return (a as string).clone() }
		f64 { return a.str() }
		DateTime { return a.str().clone() }
		Date { return a.str().clone() }
		Time { return a.str().clone() }
		else { return a.str().clone() }
	}
}

// to_toml returns `Any` as a TOML encoded value.
pub fn (a Any) to_toml() string {
	match a {
		map[string]Any {
			// TODO: more format control?
			return a.to_inline_toml()
		}
		[]Any {
			return a.to_toml()
		}
		bool, f32, f64, i64, int, u64 {
			return a.str().clone()
		}
		// NOTE if `.clone()` is not used here:
		// string { return a as string }
		// ... certain call-patterns to this function will cause a memory corruption.
		// See `tests/toml_memory_corruption_test.v` for a matching regression test.
		string {
			return '"' + escape_basic_string(a as string) + '"'
		}
		DateTime {
			return a.str().clone()
		}
		Date {
			return a.str().clone()
		}
		Time {
			return a.str().clone()
		}
		else {
			return a.str().clone()
		}
	}
}

// int returns `Any` as an integer, or zero for an integer outside its range.
pub fn (a Any) int() int {
	match a {
		int { return a }
		u64 {
			limit := if sizeof(int) == 4 { u64(2147483647) } else { u64(9223372036854775807) }
			return if a <= limit { int(a) } else { 0 }
		}
		i64 {
			if sizeof(int) == 4 && (a < -2147483648 || a > 2147483647) { return 0 }
			return int(a)
		}
		f32, f64, bool { return int(a) }
		// time.Time { return int(0) } // TODO
		else { return 0 }
	}
}

// i64 returns `Any` as a 64-bit integer, or zero for an unsigned value outside its range.
pub fn (a Any) i64() i64 {
	match a {
		i64 { return a }
		u64 { return if a <= u64(9223372036854775807) { i64(a) } else { i64(0) } }
		int, f32, f64, bool { return i64(a) }
		// time.Time { return i64(0) } // TODO
		else { return 0 }
	}
}

// u64 returns `Any` as a 64-bit unsigned integer, or zero for a negative integer.
pub fn (a Any) u64() u64 {
	match a {
		u64 { return a }
		int, i64 { return if a >= 0 { u64(a) } else { u64(0) } }
		f32, f64, bool { return u64(a) }
		// time.Time { return u64(0) } // TODO
		else { return 0 }
	}
}

// f32 returns `Any` as a 32-bit float.
pub fn (a Any) f32() f32 {
	match a {
		f32 { return a }
		int, i64, u64, f64 { return f32(a) }
		// time.Time { return f32(0) } // TODO
		else { return 0.0 }
	}
}

// f64 returns `Any` as a 64-bit float.
pub fn (a Any) f64() f64 {
	match a {
		f64 { return a }
		int, i64, u64, f32 { return f64(a) }
		// time.Time { return f64(0) } // TODO
		else { return 0.0 }
	}
}

// array returns `Any` as an array.
pub fn (a Any) array() []Any {
	if a is []Any {
		return a
	} else if a is map[string]Any {
		mut arr := []Any{}
		for _, v in a {
			arr << v
		}
		return arr
	}
	return [a]
}

// as_map returns `Any` as a map (TOML table).
pub fn (a Any) as_map() map[string]Any {
	if a is map[string]Any {
		return a
	} else if a is []Any {
		mut mp := map[string]Any{}
		for i, fi in a {
			mp['${i}'] = fi
		}
		return mp
	}
	return {
		'0': a
	}
}

// bool returns `Any` as a boolean.
pub fn (a Any) bool() bool {
	match a {
		bool { return a }
		string { return a.bool() }
		else { return false }
	}
}

// date returns `Any` as a `toml.Date` struct.
pub fn (a Any) date() Date {
	match a {
		// string {  } // TODO
		// NOTE `.clone()` is to avoid memory corruption see `pub fn (a Any) string() string`
		Date { return Date{a.str().clone()} }
		else { return Date{''} }
	}
}

// time returns `Any` as a `toml.Time` struct.
pub fn (a Any) time() Time {
	match a {
		// string {  } // TODO
		// NOTE `.clone()` is to avoid memory corruption see `pub fn (a Any) string() string`
		Time { return Time{a.str().clone()} }
		else { return Time{''} }
	}
}

// datetime returns `Any` as a `toml.DateTime` struct.
pub fn (a Any) datetime() DateTime {
	match a {
		// string {  } // TODO
		// NOTE `.clone()` is to avoid memory corruption see `pub fn (a Any) string() string`
		DateTime { return DateTime{a.str().clone()} }
		else { return DateTime{''} }
	}
}

// default_to returns `value` if `a Any` is `Null`.
// This can be used to set default values when retrieving
// values. E.g.: `toml_doc.value('wrong.key').default_to(123).int()`
pub fn (a Any) default_to(value Any) Any {
	match a {
		Null { return value }
		else { return a }
	}
}

// value queries a value from the map.
// `key` supports a small query syntax scheme:
// Maps can be queried in "dotted" form e.g. `a.b.c`.
// quoted keys are supported as `a."b.c"` or `a.'b.c'`.
// Arrays can be queried with `a[0].b[1].[2]`.
pub fn (m map[string]Any) value(key string) Any {
	return Any(m).value(key)
}

// as_strings returns the contents of the map
// as `map[string]string`
pub fn (m map[string]Any) as_strings() map[string]string {
	mut result := map[string]string{}
	for k, v in m {
		result[k] = v.string()
	}
	return result
}

// is_bare_toml_key returns whether `k` is a valid TOML bare key
// (`[A-Za-z0-9_-]+`). Any other key must be quoted on encode, or it either
// fails to parse again (e.g. a `#` truncated by a comment) or silently
// becomes a dotted path (`a.b` decodes as the table `a` holding `b`).
fn is_bare_toml_key(k string) bool {
	if k == '' {
		return false
	}
	for c in k.bytes() {
		match c {
			`a`...`z`, `A`...`Z`, `0`...`9`, `_`, `-` {}
			else {
				return false
			}
		}
	}
	return true
}

// to_toml returns the contents of the map
// as a TOML encoded `string`.
pub fn (m map[string]Any) to_toml() string {
	mut toml_text := ''
	for k, v in m {
		key := if is_bare_toml_key(k) { k } else { '"${escape_basic_string(k)}"' }
		toml_text += '${key} = ${v.to_toml()}\n'
	}
	toml_text = toml_text.trim_right('\n')
	return toml_text
}

// to_inline_toml returns the contents of the map
// as an inline table encoded TOML `string`.
pub fn (m map[string]Any) to_inline_toml() string {
	mut toml_text := '{'
	mut i := 1
	for k, v in m {
		key := if is_bare_toml_key(k) { k } else { '"${escape_basic_string(k)}"' }
		delimiter := if i < m.len { ',' } else { '' }
		toml_text += ' ${key} = ${v.to_toml()}${delimiter}'
		i++
	}
	return toml_text + ' }'
}

// value queries a value from the array.
// `key` supports a small query syntax scheme:
// The array can be queried with `[0].b[1].[2]`.
// Maps can be queried in "dotted" form e.g. `a.b.c`.
// quoted keys are supported as `a."b.c"` or `a.'b.c'`.
pub fn (a []Any) value(key string) Any {
	return Any(a).value(key)
}

// as_strings returns the contents of the array
// as `[]string`
pub fn (a []Any) as_strings() []string {
	mut sa := []string{}
	for any in a {
		sa << any.string()
	}
	return sa
}

// to_toml returns the contents of the array
// as a TOML encoded `string`.
pub fn (a []Any) to_toml() string {
	mut toml_text := '[\n'
	for any in a {
		toml_text += '  ' + any.to_toml() + ',\n'
	}
	toml_text = toml_text.trim_right(',\n')
	return toml_text + '\n]'
}

// value queries a value from the `Any` type.
// `key` supports a small query syntax scheme:
// Maps can be queried in "dotted" form e.g. `a.b.c`.
// quoted keys are supported as `a."b.c"` or `a.'b.c'`.
// Arrays can be queried with `a[0].b[1].[2]`.
pub fn (a Any) value(key string) Any {
	key_split := parse_dotted_key(key) or { return null }
	return a.value_(a, key_split)
}

// value_opt queries a value from the current element's tree. Returns an error
// if the key is not valid or there is no value for the key.
pub fn (a Any) value_opt(key string) !Any {
	key_split := parse_dotted_key(key) or { return error('invalid dotted key') }
	x := a.value_(a, key_split)
	if x is Null {
		return error('no value for key')
	}
	return x
}

// value_ returns the `Any` value found at `key`.
fn (a Any) value_(value Any, key []string) Any {
	if key.len == 0 {
		return null
	}
	mut any_value := null
	k, index := parse_array_key(key[0])
	if k == '' {
		if value is []Any {
			any_value = value[index] or { return null }
		} else {
			return null
		}
	}
	if value is map[string]Any {
		any_value = value[k] or { return null }
		if index > -1 {
			if any_value is []Any {
				any_value = any_value[index] or { return null }
			} else {
				return null
			}
		}
	}
	if key.len <= 1 {
		return any_value
	}
	match any_value {
		map[string]Any, []Any {
			return a.value_(any_value, key[1..])
		}
		else {
			return null
		}
	}
}

// reflect returns `T` with `T.<field>`'s value set to the
// value of any 1st level TOML key by the same name.
pub fn (a Any) reflect[T]() T {
	mut reflected := T{}
	$for method in T.methods {
		$if method.name == 'from_toml' {
			reflected.$method(a)
			return reflected
		}
	}
	$if T !is $struct {
		$compile_error('toml.Any.reflect: expects struct as T')
	}
	decode_struct[T](a, mut reflected)
	return reflected
}
