module jsonenc

import math
import math.bits
import time
import viltrum.jsondoc

// encode_into appends the JSON encoding of val to out without allocating and returns
// the number of bytes appended. It is generated per type at compile time, so there is
// no reflection at run time.
//
// The calls written `_ = f()` in other hot code are from V 0.5.2, whose -prod builds took
// the GC's lock around plain call statements. V 0.5.3 does not: new code can call f() as
// usual.
pub fn encode_into[T](mut out []u8, val T) int {
	own(mut out)
	start := out.len
	p := encode(mut out, unsafe { &u8(out.data) + start }, val)
	unsafe {
		out.len = int(p - &u8(out.data))
	}
	return out.len - start
}

fn encode[T](mut out []u8, at &u8, val T) &u8 {
	mut p := unsafe { at }
	// Options and pointers come first: the checks below also hold for an option or a
	// pointer of a matching type.
	$if T is $interface {
		// As x.json2 does.
		p = push(mut out, p, 'null')
	} $else $if T is $option {
		if val == none {
			p = push(mut out, p, 'null')
		} else {
			p = encode(mut out, p, unwrap(val))
		}
	} $else $if T is $pointer {
		if voidptr(val) == nil {
			p = push(mut out, p, 'null')
		} else {
			p = encode(mut out, p, *val)
		}
	} $else $if T.unaliased_typ is string {
		p = write_string(mut out, p, string(val))
	} $else $if T.unaliased_typ is bool {
		if bool(val) {
			p = push(mut out, p, 'true')
		} else {
			p = push(mut out, p, 'false')
		}
	} $else $if T.unaliased_typ is u64 {
		p = write_u64(mut out, p, u64(val))
	} $else $if T.unaliased_typ is $int {
		p = write_i64(mut out, p, i64(val))
	} $else $if T.unaliased_typ is f32 {
		p = write_float(mut out, p, f64(val), true)
	} $else $if T.unaliased_typ is $float {
		p = write_float(mut out, p, f64(val), false)
	} $else $if T.unaliased_typ is $array {
		p = put(mut out, p, `[`)
		for i, item in val {
			if i > 0 {
				p = put(mut out, p, `,`)
			}
			p = encode(mut out, p, item)
		}
		p = put(mut out, p, `]`)
	} $else $if T.unaliased_typ is $map {
		p = put(mut out, p, `{`)
		mut first := true
		for k, v in val {
			if !first {
				p = put(mut out, p, `,`)
			}
			first = false
			$if k is string {
				p = write_string(mut out, p, k)
			} $else $if k is rune {
				p = write_string(mut out, p, '${k}') // cold: rune keys are rare
			} $else $if k is u64 {
				p = put(mut out, p, `"`)
				p = write_u64(mut out, p, k)
				p = put(mut out, p, `"`)
			} $else $if k is $int {
				p = put(mut out, p, `"`)
				p = write_i64(mut out, p, i64(k))
				p = put(mut out, p, `"`)
			} $else {
				p = write_string(mut out, p, '${k}') // cold: enum and other keys are rare
			}
			p = put(mut out, p, `:`)
			p = encode(mut out, p, v)
		}
		p = put(mut out, p, `}`)
	} $else $if T.unaliased_typ is $enum {
		// By name or its @[json: 'name'], as x.json2 does by default.
		// A value with no matching member (a @[flag] combination, a cast
		// number) is written as its integer value, not as nothing.
		mut matched := false
		$for member in T.values {
			if member.value == val {
				matched = true
				mut a := jsondoc.Attrs{
					name: member.name
				}
				$for x in member.attributes {
					a.read(x.name, x.has_arg, x.arg)
				}
				p = write_string(mut out, p, a.name)
			}
		}
		if !matched {
			p = write_enum_number(mut out, p, val)
		}
	} $else $if T.unaliased_typ is $sumtype {
		$for variant in T.variants {
			if val is variant {
				p = encode_variant(mut out, p, val)
			}
		}
	} $else $if T.unaliased_typ is time.Time {
		// As vlib json does. Walking its fields fails on V master, where Time holds a &Location.
		p = write_string(mut out, p, time.Time(val).format_rfc3339())
	} $else $if T.unaliased_typ is jsondoc.Value {
		p = write_doc(mut out, p, jsondoc.Value(val))
	} $else $if T.unaliased_typ is $struct {
		p = put(mut out, p, `{`)
		p, _ = fields(mut out, p, val, true)
		p = put(mut out, p, `}`)
	} $else {
		$compile_error('viltrum.jsonenc: unsupported type')
	}
	return p
}

// write_doc writes a parsed document's value as it is. A float keeps a fraction or an
// exponent, so it does not read back as an int, and goes back as the decimal it was
// read as when the parser kept it that way (Value.as_decimal).
//
// It walks the document with a stack of open arrays and objects rather than a call
// per value: most values are leaves, and the call was a tenth of the writer. Past
// doc_depth levels it recurses, with a fresh stack.
@[direct_array_access]
fn write_doc(mut out []u8, at &u8, root jsondoc.Value) &u8 {
	mut p := unsafe { at }
	mut st := [doc_depth]DocFrame{}
	mut top := 0
	mut v := root
	for {
		match v.kind() {
			.string {
				p = write_string(mut out, p, v.as_string())
			}
			.int {
				p = write_i64(mut out, p, v.as_int())
			}
			.float {
				// a parsed float goes back with the digits it came with: the same
				// decimal, so the same double, with no rounding to binary and back
				m, e, neg, ok := v.as_decimal()
				if ok {
					p = write_decimal(mut out, p, m, e, neg)
				} else {
					p = write_doc_float(mut out, p, v.as_f64())
				}
			}
			.bool {
				if v.as_bool() {
					p = push(mut out, p, 'true')
				} else {
					p = push(mut out, p, 'false')
				}
			}
			.null {
				p = push(mut out, p, 'null')
			}
			.array, .object {
				if top == doc_depth {
					p = write_doc(mut out, p, v)
				} else {
					obj := v.kind() == .object
					p = put(mut out, p, if obj { `{` } else { `[` })
					st[top] = DocFrame{
						v:   v
						n:   v.len()
						obj: obj
					}
					top++
				}
			}
		}

		// on to the next item of the innermost open array or object, closing the
		// ones that are done
		for top > 0 && st[top - 1].i == st[top - 1].n {
			top--
			p = put(mut out, p, if st[top].obj { `}` } else { `]` })
		}
		if top == 0 {
			return p
		}
		t := top - 1
		i := st[t].i
		st[t].i = i + 1
		if i > 0 {
			p = put(mut out, p, `,`)
		}
		if st[t].obj {
			p = write_string(mut out, p, st[t].v.key(i))
			p = put(mut out, p, `:`)
			v = st[t].v.value(i)
		} else {
			v = st[t].v.at(i)
		}
	}
	return p
}

// doc_depth is how many open arrays and objects write_doc keeps on its own stack.
const doc_depth = 64

// DocFrame is an array or object write_doc is in: i of its n items are written.
struct DocFrame {
	v   jsondoc.Value
	n   int
	obj bool
mut:
	i int
}

const pow10_f64 = [1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14,
	1e15, 1e16, 1e17]!
const pow10_u64 = [u64(1), 10, 100, 1000, 10000, 100000, 1000000, 10000000, 100000000, 1000000000,
	10000000000, 100000000000, 1000000000000, 10000000000000, 100000000000000, 1000000000000000,
	10000000000000000, 100000000000000000, 1000000000000000000, 10000000000000000000]!

// write_doc_float writes a document's float as plain decimals when it has few: the first
// d for which f * 10^d is a whole number x below 2^53 with x / 10^d == f, where both are
// exact doubles, so the text reads back as f (its reader rounds x / 10^d correctly too).
// That is cheapest for the short fractions JSON bodies carry (prices, coordinates); the
// others go through Grisu2 (grisu.v). Either way the text keeps a fraction or an
// exponent: it reads back as a float, not an int.
@[direct_array_access]
fn write_doc_float(mut out []u8, at &u8, f f64) &u8 {
	mut p := unsafe { at }
	a := math.abs(f)
	for d in 0 .. 8 { // past 7 places Grisu2 is cheaper than more tries
		x := a * pow10_f64[d]
		if !(x < 9007199254740992.0) { // NaN and infinities too: C's cast of them is undefined
			break
		}
		n := C.viltrum_f2u(x)
		if f64(n) == x && x / pow10_f64[d] == a {
			if math.signbit(f) {
				p = put(mut out, p, `-`)
			}
			p = write_u64(mut out, p, n / pow10_u64[d])
			p = put(mut out, p, `.`)
			if d == 0 {
				return put(mut out, p, `0`)
			}
			frac := n % pow10_u64[d]
			mut q := d - 1
			for q > 0 && frac < pow10_u64[q] {
				p = put(mut out, p, `0`)
				q--
			}
			return write_u64(mut out, p, frac)
		}
	}
	if math.is_nan(f) || math.is_inf(f, 0) {
		return push(mut out, p, 'null')
	}
	return write_grisu(mut out, p, f)
}

// encode_variant writes a sum type's value; a struct gets a `"_type"` member naming
// it, as x.json2 does.
fn encode_variant[T](mut out []u8, at &u8, val T) &u8 {
	mut p := unsafe { at }
	$if T.unaliased_typ is time.Time {
		p = encode(mut out, p, val)
	} $else $if T.unaliased_typ is $struct {
		p = put(mut out, p, `{`)
		q, first := fields(mut out, p, val, true)
		p = q
		p = key(mut out, p, '_type', first)
		p = write_string(mut out, p, short_name(T.name))
		p = put(mut out, p, `}`)
	} $else {
		p = encode(mut out, p, val)
	}
	return p
}

// fields writes val's fields as object members, an embedded struct's in its place as
// x.json2 does, and also returns whether it wrote none while first was set.
// shortcut: an embedded field named like an outer one is written twice, where x.json2
// prefixes it; handle that when someone needs it.
fn fields[T](mut out []u8, at &u8, val T, was_first bool) (&u8, bool) {
	mut p := unsafe { at }
	mut first := was_first
	$for field in T.fields {
		$if field.is_embed {
			p, first = fields(mut out, p, val.$(field.name), first)
		} $else {
			mut plain := true
			$for attr in field.attributes {
				_ = attr // V master takes no `$for _`
				plain = false
			}
			// No attributes, not an option or pointer: always written, as before #110. The
			// checks are constants in the generated C; the general path cost json/50 +25% Ir.
			if plain && !field.is_option && field.indirections == 0 {
				p = key(mut out, p, field.name, first)
				first = false
				p = encode(mut out, p, val.$(field.name))
			} else {
				mut a := jsondoc.Attrs{
					name: field.name
				}
				$for x in field.attributes {
					a.read(x.name, x.has_arg, x.arg)
				}
				if !a.skip && keep(val.$(field.name), a.omitempty, a.keep_null) {
					p = key(mut out, p, a.name, first)
					first = false
					$if field.typ is string {
						if a.raw {
							p = write_raw(mut out, p, val.$(field.name))
						} else {
							p = encode(mut out, p, val.$(field.name))
						}
					} $else {
						p = encode(mut out, p, val.$(field.name))
					}
				}
			}
		}
	}
	return p, first
}

// write_raw writes a @[raw] string field: JSON text, as vlib json decodes into one,
// written as it is; empty, it is null.
fn write_raw(mut out []u8, at &u8, s string) &u8 {
	if s.len == 0 {
		return push(mut out, at, 'null')
	}
	return push(mut out, at, s)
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
		return voidptr(val) == nil
	}
	return false
}

// is_empty is x.json2's test for @[omitempty]: zero, '', false, no items, none, nil,
// the first enum value, or a struct equal to its defaults.
fn is_empty[T](val T) bool {
	$if T is $option {
		return val == none || is_empty(unwrap(val))
	} $else $if T is $pointer {
		return voidptr(val) == nil
	} $else $if T.unaliased_typ is string {
		return string(val) == ''
	} $else $if T.unaliased_typ is bool {
		return !bool(val)
	} $else $if T.unaliased_typ is $int || T.unaliased_typ is $float {
		return val == 0
	} $else $if T.unaliased_typ is $array || T.unaliased_typ is $map {
		return val.len == 0
	} $else $if T.unaliased_typ is $enum {
		return val == T(0)
	} $else $if T.unaliased_typ is $struct {
		return val == T{}
	}
	return false
}

fn unwrap[T](val ?T) T {
	return val or { T{} }
}

// The writers take the address they write at and return the one after what they wrote:
// out.len is only set where out grows and at the end. Kept in the array it was loaded and
// stored for every quote and comma, and each byte waited for the one before it.

// own copies out when it is a slice: writing in place would change the array behind it.
fn own(mut out []u8) {
	if out.flags.has(.is_slice) {
		out = out.clone() // cold: responses are written into whole arrays
	}
}

// room makes sure n more bytes fit at `at` and returns where they go: at, unless out had
// to grow.
@[inline]
fn room(mut out []u8, at &u8, n i64) &u8 {
	if i64(out.cap) - unsafe { i64(at - &u8(out.data)) } >= n {
		return unsafe { at }
	}
	return grow(mut out, at, n)
}

@[noinline]
fn grow(mut out []u8, at &u8, n i64) &u8 {
	len := unsafe { i64(at - &u8(out.data)) }
	if len + n > max_int {
		panic('jsonenc: the text is longer than an array can be') // cold: past 2 GiB
	}
	unsafe {
		out.len = int(len)
	}
	out.ensure_cap(int(len + n)) // cold: doubles, up to the largest text written
	return unsafe { &u8(out.data) + len }
}

@[inline]
fn put(mut out []u8, at &u8, c u8) &u8 {
	mut p := room(mut out, at, 1)
	unsafe {
		*p = c
		return p + 1
	}
}

@[inline]
fn put_many(mut out []u8, at &u8, s &u8, n int) &u8 {
	if n <= 0 {
		return unsafe { at }
	}
	p := room(mut out, at, n)
	unsafe {
		C.memcpy(p, s, n)
		return p + n
	}
}

@[inline]
fn push(mut out []u8, at &u8, s string) &u8 {
	return put_many(mut out, at, s.str, s.len)
}

// key writes a struct field's separator and `"name":` behind one capacity check.
@[inline]
fn key(mut out []u8, at &u8, name string, first bool) &u8 {
	mut p := room(mut out, at, i64(name.len) + 4)
	unsafe {
		if !first {
			*p = `,`
			p++
		}
		*p = `"`
		C.memcpy(p + 1, name.str, name.len)
		p[name.len + 1] = `"`
		p[name.len + 2] = `:`
		return p + name.len + 3
	}
}

const hex_digits = '0123456789abcdef'

// write_string escapes per RFC 8259: quote, backslash and control bytes. UTF-8
// passes through unchanged. A string with nothing to escape, the usual case, goes
// out quotes and all behind one capacity check, inlined; the rest takes the call.
@[direct_array_access; inline]
fn write_string(mut out []u8, at &u8, s string) &u8 {
	mut p := room(mut out, at, i64(s.len) + 2)
	$if amd64 && !tinyc {
		if s.len <= 32 {
			unsafe {
				if C.viltrum_json_copy_short(p + 1, s.str, s.len) == 0 {
					p[0] = `"`
					p[s.len + 1] = `"`
					return p + s.len + 2
				}
			}
		}
	}
	i := next_special(s, 0)
	if i == s.len {
		unsafe {
			p[0] = `"`
			C.memcpy(p + 1, s.str, s.len)
			p[s.len + 1] = `"`
			return p + s.len + 2
		}
	}
	return write_string_escaped(mut out, p, s, i)
}

// write_string_escaped writes s, whose first byte to escape is at first.
@[direct_array_access; noinline]
fn write_string_escaped(mut out []u8, at &u8, s string, first int) &u8 {
	mut i := first
	mut p := put(mut out, at, `"`)
	mut run := 0
	for i < s.len {
		c := s[i]
		p = put_many(mut out, p, unsafe { s.str + run }, i - run)
		run = i + 1
		p = put(mut out, p, `\\`)
		match c {
			`"` {
				p = put(mut out, p, `"`)
			}
			`\\` {
				p = put(mut out, p, `\\`)
			}
			`\n` {
				p = put(mut out, p, `n`)
			}
			`\r` {
				p = put(mut out, p, `r`)
			}
			`\t` {
				p = put(mut out, p, `t`)
			}
			0x08 {
				p = put(mut out, p, `b`)
			}
			0x0c {
				p = put(mut out, p, `f`)
			}
			else {
				p = push(mut out, p, 'u00')
				p = put(mut out, p, hex_digits[c >> 4])
				p = put(mut out, p, hex_digits[c & 0xf])
			}
		}

		i = next_special(s, i + 1)
	}
	p = put_many(mut out, p, unsafe { s.str + run }, s.len - run)
	return put(mut out, p, `"`)
}

// next_special is the index of the first byte of s at or after from that needs
// escaping, s.len for none. 16 bytes a turn with SSE2, then eight; the tail is the last eight bytes of s
// again when this call has already found their bytes before i clean (an escape below
// from would flag, and could flag the bytes above it). The rest goes a byte at a time.
@[direct_array_access; inline]
fn next_special(s string, from int) int {
	mut i := from
	$if amd64 && !tinyc {
		if s.len - i >= 16 {
			i = skip16(s, i)
		}
	}
	for i + 8 <= s.len {
		m := special8(unsafe { s.str + i })
		if m != 0 {
			return i + (bits.trailing_zeros_64(m) >> 3)
		}
		i += 8
	}
	if i < s.len && s.len - 8 >= from {
		m := special8(unsafe { s.str + s.len - 8 })
		if m != 0 {
			return s.len - 8 + (bits.trailing_zeros_64(m) >> 3)
		}
		return s.len
	}
	for i < s.len {
		if escaped[s[i]] != 0 {
			return i
		}
		i++
	}
	return s.len
}

// skip16 returns the first byte of s at or after from that needs escaping, or where
// fewer than 16 are left: SSE2, 16 bytes a turn. Out of line, so that the short strings
// most bodies carry pay one comparison for it in next_special, inlined everywhere.
@[direct_array_access; noinline]
fn skip16(s string, from int) int {
	mut i := from
	$if amd64 && !tinyc {
		for i + 16 <= s.len {
			m := C.viltrum_json_special16(unsafe { s.str + i })
			if m != 0 {
				return i + bits.trailing_zeros_32(m)
			}
			i += 16
		}
	}
	return i
}

// escaped flags the bytes write_string escapes: quote, backslash and control bytes.
const escaped = make_escaped()

fn make_escaped() [256]u8 {
	mut t := [256]u8{}
	for c in 0 .. 0x20 {
		t[c] = 1
	}
	t[`"`] = 1
	t[`\\`] = 1
	return t
}

// special8 flags (bit 7 of each byte) which of the eight bytes at p are a quote, a
// backslash or below 0x20: the has-less and has-zero word tests. Bytes above a flagged
// one may be flagged wrongly, never the lowest, so the lowest set bit is the first
// byte to escape. jsondoc.Doc.string_node has the same test for reading.
@[inline]
fn special8(p &u8) u64 {
	mut w := u64(0)
	// Callers ensure eight readable bytes. The lowest byte must come first.
	unsafe { C.memcpy(&w, p, 8) }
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

// write_u64 writes n in decimal straight into out, from its last digit back: a scratch array costs its zeroing and a memcpy call per number. Inlined,
// like key(): most numbers are a few digits, and a call cost as much as writing them.
@[direct_array_access; inline]
fn write_u64(mut out []u8, at &u8, n u64) &u8 {
	start := room(mut out, at, 20)
	// the bit scan costs more than two compares for the small numbers most bodies carry
	digits := if n < 100 { 1 + int(n >= 10) } else { C.viltrum_digits64(n) }
	unsafe {
		mut p := start + digits
		mut v := n
		for v >= 100 {
			r := int(v % 100) * 2
			v /= 100
			p -= 2
			p[0] = digit_pairs[r]
			p[1] = digit_pairs[r + 1]
		}
		if v >= 10 {
			r := int(v) * 2
			p -= 2
			p[0] = digit_pairs[r]
			p[1] = digit_pairs[r + 1]
		} else {
			p--
			p[0] = u8(`0` + v)
		}
		return start + digits
	}
}

@[inline]
fn write_i64(mut out []u8, at &u8, n i64) &u8 {
	if n < 0 {
		return write_u64(mut out, put(mut out, at, `-`), u64(-(n + 1)) + 1)
	}
	return write_u64(mut out, at, u64(n))
}

// write_enum_number writes the backing value of an enum, as x.json2 does.
fn write_enum_number[T](mut out []u8, at &u8, val T) &u8 {
	// The comparison happens in the enum's C type, which is unsigned for an unsigned
	// backing type.
	if unsafe { T(-1) } < unsafe { T(0) } {
		return write_i64(mut out, at, i64(val))
	}
	mut bits := u64(val)
	if sizeof(T) < 8 {
		// A narrow enum is passed as an `int`, which sign-extends large values.
		bits &= (u64(1) << (sizeof(T) * 8)) - 1
	}
	return write_u64(mut out, at, bits)
}

#include <stdlib.h>
#include "@VMODROOT/jsondoc/scan.h"
#include "@VMODROOT/jsondoc/mul128.h"

fn C.strtod(&char, voidptr) f64
fn C.viltrum_json_special16(p &u8) u32
fn C.viltrum_json_copy_short(to &u8, p &u8, n int) u32
fn C.viltrum_digits64(n u64) int
fn C.viltrum_f2u(x f64) u64

// write_float prints the shortest of %.15g, %.16g, %.17g that parses back to the same
// value (f32: %.6g to %.9g, compared as f32); NaN and infinities are null.
fn write_float(mut out []u8, at &u8, f f64, is32 bool) &u8 {
	if math.is_nan(f) || math.is_inf(f, 0) {
		return push(mut out, at, 'null')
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
	mut p := room(mut out, at, n)
	unsafe {
		C.memcpy(p, &tmp[0], n)
		return p + n
	}
}
