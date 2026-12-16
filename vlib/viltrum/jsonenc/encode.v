module jsonenc

import math
import math.bits
import time
import viltrum.jsondoc

// encode_into appends the JSON encoding of val to out without allocating and returns
// the number of bytes appended. It is generated per type at compile time, so there is
// no reflection at run time.
//
// V 0.5.2 -prod builds with Boehm pin every by-value struct or array of pointers in
// scope around each call statement: they walk all its pointers and, past 32, take
// the global GC lock. Encoding a 40-item page that way serialized every worker. So
// every call made while a struct or array is in scope is written as `_ = f()`, an
// assignment, which is not pinned. Keep it that way: scripts/gcpin_check.sh fails CI
// on a pin in the hot path.
pub fn encode_into[T](mut out []u8, val T) int {
	start := out.len
	_ = encode(mut out, val)
	return out.len - start
}

fn encode[T](mut out []u8, val T) bool {
	// Options and pointers come first: the checks below also hold for an option or a
	// pointer of a matching type.
	$if T is $interface {
		// As x.json2 does.
		_ = push(mut out, 'null')
	} $else $if T is $option {
		if val == none {
			_ = push(mut out, 'null')
		} else {
			_ = encode(mut out, unwrap(val))
		}
	} $else $if T is $pointer {
		if voidptr(val) == unsafe { nil } {
			_ = push(mut out, 'null')
		} else {
			_ = encode(mut out, *val)
		}
	} $else $if T.unaliased_typ is string {
		_ = write_string(mut out, string(val))
	} $else $if T.unaliased_typ is bool {
		if bool(val) {
			_ = push(mut out, 'true')
		} else {
			_ = push(mut out, 'false')
		}
	} $else $if T.unaliased_typ is u64 {
		_ = write_u64(mut out, u64(val))
	} $else $if T.unaliased_typ is $int {
		_ = write_i64(mut out, i64(val))
	} $else $if T.unaliased_typ is f32 {
		_ = write_float(mut out, f64(val), true)
	} $else $if T.unaliased_typ is $float {
		_ = write_float(mut out, f64(val), false)
	} $else $if T.unaliased_typ is $array {
		_ = put(mut out, `[`)
		for i, item in val {
			if i > 0 {
				_ = put(mut out, `,`)
			}
			_ = encode(mut out, item)
		}
		_ = put(mut out, `]`)
	} $else $if T.unaliased_typ is $map {
		_ = put(mut out, `{`)
		mut first := true
		for k, v in val {
			if !first {
				_ = put(mut out, `,`)
			}
			first = false
			$if k is string {
				_ = write_string(mut out, k)
			} $else $if k is rune {
				_ = write_string(mut out, '${k}') // cold: rune keys are rare
			} $else $if k is u64 {
				_ = put(mut out, `"`)
				_ = write_u64(mut out, k)
				_ = put(mut out, `"`)
			} $else $if k is $int {
				_ = put(mut out, `"`)
				_ = write_i64(mut out, i64(k))
				_ = put(mut out, `"`)
			} $else {
				_ = write_string(mut out, '${k}') // cold: enum and other keys are rare
			}
			_ = put(mut out, `:`)
			_ = encode(mut out, v)
		}
		_ = put(mut out, `}`)
	} $else $if T.unaliased_typ is $enum {
		// By name or its @[json: 'name'], as x.json2 does by default.
		$for member in T.values {
			if member.value == val {
				_ = write_string(mut out, field_attrs(member.name, member.attrs).name)
			}
		}
	} $else $if T.unaliased_typ is $sumtype {
		$for variant in T.variants {
			if val is variant {
				_ = encode_variant(mut out, val)
			}
		}
	} $else $if T.unaliased_typ is time.Time {
		// As vlib json does. Walking its fields fails on V master, where Time holds a &Location.
		_ = write_string(mut out, time.Time(val).format_rfc3339())
	} $else $if T.unaliased_typ is jsondoc.Value {
		_ = write_doc(mut out, jsondoc.Value(val))
	} $else $if T.unaliased_typ is $struct {
		_ = put(mut out, `{`)
		_ = fields(mut out, val, true)
		_ = put(mut out, `}`)
	} $else {
		$compile_error('viltrum.jsonenc: unsupported type')
	}
	return true
}

// write_doc writes a parsed document's value as it is. A float keeps a fraction or an
// exponent, so it does not read back as an int.
fn write_doc(mut out []u8, v jsondoc.Value) bool {
	match v.kind() {
		.null {
			_ = push(mut out, 'null')
		}
		.bool {
			if v.as_bool() {
				_ = push(mut out, 'true')
			} else {
				_ = push(mut out, 'false')
			}
		}
		.int {
			_ = write_i64(mut out, v.as_int())
		}
		.float {
			_ = write_doc_float(mut out, v.as_f64())
		}
		.string {
			_ = write_string(mut out, v.as_string())
		}
		.array {
			_ = put(mut out, `[`)
			for i in 0 .. v.len() {
				if i > 0 {
					_ = put(mut out, `,`)
				}
				_ = write_doc(mut out, v.at(i))
			}
			_ = put(mut out, `]`)
		}
		.object {
			_ = put(mut out, `{`)
			for i in 0 .. v.len() {
				if i > 0 {
					_ = put(mut out, `,`)
				}
				_ = write_string(mut out, v.key(i))
				_ = put(mut out, `:`)
				_ = write_doc(mut out, v.value(i))
			}
			_ = put(mut out, `}`)
		}
	}

	return true
}

const pow10_f64 = [1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14,
	1e15, 1e16, 1e17]!
const pow10_u64 = [u64(1), 10, 100, 1000, 10000, 100000, 1000000, 10000000, 100000000, 1000000000,
	10000000000, 100000000000, 1000000000000, 10000000000000, 100000000000000, 1000000000000000,
	10000000000000000, 100000000000000000]!

// write_doc_float writes a document's float as plain decimals when it has few: the first
// p for which f * 10^p is a whole number x below 2^53 with x / 10^p == f, where both are
// exact doubles, so the text reads back as f (its reader rounds x / 10^p correctly too).
// That takes no printf for the fractions JSON bodies carry. Others are written with 17
// significant digits. Either way the text keeps a fraction or an exponent: it reads
// back as a float, not an int.
@[direct_array_access]
fn write_doc_float(mut out []u8, f f64) bool {
	a := math.abs(f)
	for p in 0 .. pow10_f64.len {
		x := a * pow10_f64[p]
		if x >= 9007199254740992.0 {
			break
		}
		if x == math.floor(x) && x / pow10_f64[p] == a {
			if math.signbit(f) {
				_ = put(mut out, `-`)
			}
			n := u64(x)
			_ = write_u64(mut out, n / pow10_u64[p])
			_ = put(mut out, `.`)
			if p == 0 {
				return put(mut out, `0`)
			}
			frac := n % pow10_u64[p]
			mut q := p - 1
			for q > 0 && frac < pow10_u64[q] {
				_ = put(mut out, `0`)
				q--
			}
			return write_u64(mut out, frac)
		}
	}
	if math.is_nan(f) || math.is_inf(f, 0) {
		return push(mut out, 'null')
	}
	// 17 significant digits always read back as the same double: not always the
	// shortest text, but one printf instead of write_float's search with strtod
	mut tmp := [32]u8{}
	start := out.len
	_ = put_many(mut out, &tmp[0], unsafe { C.snprintf(&char(&tmp[0]), 32, c'%.17g', f) })
	for i in start .. out.len {
		c := out[i]
		if c == `.` || c == `e` || c == `n` {
			return true
		}
	}
	return push(mut out, '.0')
}

// encode_variant writes a sum type's value; a struct gets a `"_type"` member naming
// it, as x.json2 does.
fn encode_variant[T](mut out []u8, val T) bool {
	$if T.unaliased_typ is time.Time {
		_ = encode(mut out, val)
	} $else $if T.unaliased_typ is $struct {
		_ = put(mut out, `{`)
		first := fields(mut out, val, true)
		_ = key(mut out, '_type', first)
		_ = write_string(mut out, short_name(T.name))
		_ = put(mut out, `}`)
	} $else {
		_ = encode(mut out, val)
	}
	return true
}

// fields writes val's fields as object members, an embedded struct's in its place as
// x.json2 does, and returns whether it wrote none while first was set.
// shortcut: an embedded field named like an outer one is written twice, where x.json2
// prefixes it; handle that when someone needs it.
fn fields[T](mut out []u8, val T, was_first bool) bool {
	mut first := was_first
	$for field in T.fields {
		$if field.is_embed {
			first = fields(mut out, val.$(field.name), first)
		} $else {
			// No attributes, not an option or pointer: always written, as before #110. The
			// checks are constants in the generated C; the general path cost json/50 +25% Ir.
			if field.attrs.len == 0 && !field.is_option && field.indirections == 0 {
				_ = key(mut out, field.name, first)
				first = false
				_ = encode(mut out, val.$(field.name))
			} else {
				a := field_attrs(field.name, field.attrs)
				if !a.skip && keep(val.$(field.name), a.omitempty, a.keep_null) {
					_ = key(mut out, a.name, first)
					first = false
					$if field.typ is string {
						if a.raw {
							_ = write_raw(mut out, val.$(field.name))
						} else {
							_ = encode(mut out, val.$(field.name))
						}
					} $else {
						_ = encode(mut out, val.$(field.name))
					}
				}
			}
		}
	}
	return first
}

// field_attrs reads a field's (or enum value's) attributes as x.json2 does: its key,
// and whether to skip it, leave it out when empty, or write null for none. A field
// without attributes never gets here: fields() writes it directly.
// A struct, not a multi-return: V master (12-07) types the first name of a multi-return
// destructured inside $for as the whole tuple.
struct Attrs {
	name      string
	skip      bool
	omitempty bool
	keep_null bool
	raw       bool
}

fn field_attrs(name string, attrs []string) Attrs {
	mut key_name := name
	mut omitempty := false
	mut keep_null := false
	mut raw := false
	for a in attrs {
		if a == 'raw' {
			raw = true
		} else if a == 'skip' {
			return Attrs{
				name: name
				skip: true
			}
		} else if a == 'omitempty' {
			omitempty = true
		} else if a == 'required' || a == 'json_null' {
			keep_null = true
		} else if a.starts_with('json:') {
			key_name = attr_value(a)
			if key_name == '-' {
				return Attrs{
					name: name
					skip: true
				}
			}
		}
	}
	return Attrs{
		name:      key_name
		omitempty: omitempty
		keep_null: keep_null
		raw:       raw
	}
}

// write_raw writes a @[raw] string field: JSON text, as vlib json decodes into one,
// written as it is; empty, it is null.
fn write_raw(mut out []u8, s string) bool {
	if s.len == 0 {
		return push(mut out, 'null')
	}
	return push(mut out, s)
}

// attr_value is the text after `json:`, unquoted, as a view into a.
fn attr_value(a string) string {
	mut i := 5
	mut j := a.len
	for i < j && a[i] == ` ` {
		i++
	}
	for j > i && a[j - 1] == ` ` {
		j--
	}
	if j - i > 1 && (a[i] == `'` || a[i] == `"`) && a[j - 1] == a[i] {
		i++
		j--
	}
	return unsafe { tos(a.str + i, j - i) }
}

// short_name drops the module from a type name, as x.json2's `_type` does.
fn short_name(s string) string {
	i := s.last_index_u8(`.`) + 1
	return unsafe { tos(s.str + i, s.len - i) }
}

// keep reports whether a struct field is written: never when nil, when none only
// with @[required] or @[json_null], when empty not with @[omitempty].
@[inline]
fn keep[T](val T, omitempty bool, keep_null bool) bool {
	if is_none(val) {
		return keep_null && !omitempty
	}
	if is_nil(val) {
		return false
	}
	return !omitempty || !is_empty(val)
}

// is_none and is_nil only return under $if: V 0.5.2 miscompiles an `if val == none`
// branch in an option's $if.
@[inline]
fn is_none[T](val T) bool {
	$if T is $option {
		return val == none
	}
	return false
}

@[inline]
fn is_nil[T](val T) bool {
	$if T is $pointer {
		return voidptr(val) == unsafe { nil }
	}
	return false
}

// is_empty is x.json2's test for @[omitempty]: zero, '', false, no items, none, nil,
// the first enum value, or a struct equal to its defaults.
fn is_empty[T](val T) bool {
	$if T is $option {
		return val == none || is_empty(unwrap(val))
	} $else $if T is $pointer {
		return voidptr(val) == unsafe { nil }
	} $else $if T.unaliased_typ is string {
		return string(val) == ''
	} $else $if T.unaliased_typ is bool {
		return !bool(val)
	} $else $if T.unaliased_typ is $int || T.unaliased_typ is $float {
		return val == 0
	} $else $if T.unaliased_typ is $array || T.unaliased_typ is $map {
		return val.len == 0
	} $else $if T.unaliased_typ is $enum {
		return val == unsafe { T(0) }
	} $else $if T.unaliased_typ is $struct {
		return val == T{}
	}
	return false
}

fn unwrap[T](val ?T) T {
	return val or { T{} }
}

// The writers below append in place while out has room and fall back to <<
// otherwise. A push per byte was a fifth of json-comp's profile: each one is a call
// that rechecks length, capacity and slice flags.

// room reports whether n more bytes fit in out without growing it or unsharing a slice.
@[inline]
fn room(out []u8, n int) bool {
	return out.len + n <= out.cap && !out.flags.has(.is_slice)
}

@[inline]
fn put(mut out []u8, c u8) bool {
	if room(out, 1) {
		unsafe {
			(&u8(out.data))[out.len] = c
			out.len++
		}
	} else {
		out << c
	}
	return true
}

@[inline]
fn put_many(mut out []u8, p &u8, n int) bool {
	if n <= 0 {
		return true
	}
	if room(out, n) {
		unsafe {
			C.memcpy(&u8(out.data) + out.len, p, n)
			out.len += n
		}
	} else {
		unsafe { out.push_many(p, n) }
	}
	return true
}

@[inline]
fn push(mut out []u8, s string) bool {
	return put_many(mut out, s.str, s.len)
}

// key writes a struct field's separator and `"name":` behind one capacity check. Kept
// this small so it inlines into every field: as one function with the slow path, its
// call and register saves cost more than the bytes it writes.
@[inline]
fn key(mut out []u8, name string, first bool) bool {
	if !room(out, name.len + 4) {
		return key_slow(mut out, name, first)
	}
	unsafe {
		mut p := &u8(out.data) + out.len
		if !first {
			*p = `,`
			p++
		}
		*p = `"`
		C.memcpy(p + 1, name.str, name.len)
		p[name.len + 1] = `"`
		p[name.len + 2] = `:`
		out.len = int(p + name.len + 3 - &u8(out.data))
	}
	return true
}

@[noinline]
fn key_slow(mut out []u8, name string, first bool) bool {
	if !first {
		_ = put(mut out, `,`)
	}
	_ = put(mut out, `"`)
	_ = push(mut out, name)
	_ = put(mut out, `"`)
	return put(mut out, `:`)
}

const hex_digits = '0123456789abcdef'

// write_string escapes per RFC 8259: quote, backslash and control bytes. UTF-8
// passes through unchanged. A string with nothing to escape, the usual case, goes
// out quotes and all behind one capacity check.
@[direct_array_access]
fn write_string(mut out []u8, s string) bool {
	mut i := next_special(s, 0)
	if i == s.len && room(out, s.len + 2) {
		unsafe {
			mut p := &u8(out.data) + out.len
			p[0] = `"`
			C.memcpy(p + 1, s.str, s.len)
			p[s.len + 1] = `"`
			out.len += s.len + 2
		}
		return true
	}
	_ = put(mut out, `"`)
	mut run := 0
	for i < s.len {
		c := s[i]
		_ = put_many(mut out, unsafe { s.str + run }, i - run)
		run = i + 1
		_ = put(mut out, `\\`)
		match c {
			`"` {
				_ = put(mut out, `"`)
			}
			`\\` {
				_ = put(mut out, `\\`)
			}
			`\n` {
				_ = put(mut out, `n`)
			}
			`\r` {
				_ = put(mut out, `r`)
			}
			`\t` {
				_ = put(mut out, `t`)
			}
			0x08 {
				_ = put(mut out, `b`)
			}
			0x0c {
				_ = put(mut out, `f`)
			}
			else {
				_ = push(mut out, 'u00')
				_ = put(mut out, hex_digits[c >> 4])
				_ = put(mut out, hex_digits[c & 0xf])
			}
		}

		i = next_special(s, i + 1)
	}
	_ = put_many(mut out, unsafe { s.str + run }, s.len - run)
	_ = put(mut out, `"`)
	return true
}

// next_special is the index of the first byte of s at or after from that needs
// escaping, s.len for none. Eight bytes a turn, then the tail one by one.
@[direct_array_access; inline]
fn next_special(s string, from int) int {
	mut i := from
	for i + 8 <= s.len {
		m := special8(unsafe { s.str + i })
		if m != 0 {
			return i + (bits.trailing_zeros_64(m) >> 3)
		}
		i += 8
	}
	for i < s.len {
		c := s[i]
		if c < 0x20 || c == `"` || c == `\\` {
			return i
		}
		i++
	}
	return s.len
}

// special8 flags (bit 7 of each byte) which of the eight bytes at p are a quote, a
// backslash or below 0x20: the has-less and has-zero word tests. Bytes above a flagged
// one may be flagged wrongly, never the lowest, so the lowest set bit is the first
// byte to escape. jsondoc.Doc.string_node has the same test for reading.
@[inline]
fn special8(p &u8) u64 {
	mut w := u64(0)
	// Callers ensure eight readable bytes. The lowest byte must come first.
	unsafe { vmemcpy(&w, p, 8) }
	$if big_endian {
		w = bits.reverse_bytes_64(w)
	}
	q := w ^ 0x2222222222222222
	b := w ^ 0x5c5c5c5c5c5c5c5c
	return ((w - 0x2020202020202020) & ~w | (q - 0x0101010101010101) & ~q | (b - 0x0101010101010101) & ~b) & 0x8080808080808080
}

// digit_pairs is "00".."99", for writing integers two digits per division.
const digit_pairs = make_digit_pairs()

fn make_digit_pairs() [200]u8 {
	mut t := [200]u8{}
	for k in 0 .. 100 {
		t[2 * k] = u8(`0` + k / 10)
		t[2 * k + 1] = u8(`0` + k % 10)
	}
	return t
}

@[direct_array_access]
fn write_u64(mut out []u8, n u64) bool {
	mut tmp := [20]u8{}
	mut i := 20
	mut v := n
	for v >= 100 {
		r := int(v % 100) * 2
		v /= 100
		i -= 2
		tmp[i] = digit_pairs[r]
		tmp[i + 1] = digit_pairs[r + 1]
	}
	if v >= 10 {
		r := int(v) * 2
		i -= 2
		tmp[i] = digit_pairs[r]
		tmp[i + 1] = digit_pairs[r + 1]
	} else {
		i--
		tmp[i] = u8(`0` + v)
	}
	_ = put_many(mut out, &tmp[i], 20 - i)
	return true
}

fn write_i64(mut out []u8, n i64) bool {
	if n < 0 {
		_ = put(mut out, `-`)
		return write_u64(mut out, u64(-(n + 1)) + 1)
	}
	return write_u64(mut out, u64(n))
}

#include <stdlib.h>

fn C.strtod(&char, voidptr) f64

// write_float prints the shortest of %.15g, %.16g, %.17g that parses back to the same
// value (f32: %.6g to %.9g, compared as f32); NaN and infinities are null.
fn write_float(mut out []u8, f f64, is32 bool) bool {
	if math.is_nan(f) || math.is_inf(f, 0) {
		return push(mut out, 'null')
	}
	mut tmp := [32]u8{}
	lo := if is32 { 6 } else { 15 }
	hi := if is32 { 10 } else { 18 }
	mut n := 0
	unsafe {
		for prec in lo .. hi {
			n = C.snprintf(&char(&tmp[0]), 32, c'%.*g', prec, f)
			back := C.strtod(&char(&tmp[0]), nil)
			if (is32 && f32(back) == f32(f)) || back == f {
				break
			}
		}
	}
	_ = put_many(mut out, &tmp[0], n)
	return true
}
