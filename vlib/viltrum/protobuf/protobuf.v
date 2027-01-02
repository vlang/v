module protobuf

import math

// A protobuf (proto3) codec generated per type at compile time, as jsonenc is. Fields
// are numbered as V numbers enum values: the first is 1, each next one more, and
// @[pb: N] sets a field's number (the ones after it go on from N). @[pb: '-'] keeps a
// field off the wire. See docs/design/2.x-grpc.md for the type mapping.
//
// Calls made while a struct is in scope are written `_ = f()`: V 0.5.2 -prod with Boehm
// pins by-value structs around call statements, not around assignments (see jsonenc).

const wire_varint = 0
const wire_fixed64 = 1
const wire_len = 2
const wire_fixed32 = 5

// max_decode_depth bounds how deeply nested messages a decode accepts, so a small
// message of nested length prefixes cannot exhaust the stack.
const max_decode_depth = 100

// encode_into appends val's encoding to out and returns the number of bytes appended.
// It allocates nothing once out has room.
pub fn encode_into[T](mut out []u8, val T) int {
	start := out.len
	_ = message(mut out, val)
	return out.len - start
}

// decode reads the message in b into val, over what val already holds, as protobuf
// merges. A string or []u8 field is a view into b, valid as long as b is. false when b is
// not a well-formed message for T; val may then be partly written.
pub fn decode[T](b []u8, mut val T) bool {
	return decode_message(b, 0, b.len, mut val, 0)
}

fn message[T](mut out []u8, val T) bool {
	mut next := 1
	$for field in T.fields {
		// Why both: see jsondoc.Attrs. The attrs check is a constant in the generated C.
		mut num := next
		$if new_int ? {
			$for x in field.attributes {
				num = field_number(x.name, x.arg, num)
			}
		} $else {
			if field.attrs.len > 0 {
				for x in field.attrs {
					num = field_number(x, '', num)
				}
			}
		}
		if num > 0 {
			next = num + 1
			_ = field_value(mut out, num, val.$(field.name))
		}
	}
	return true
}

// field_number is N when the attribute is @[pb: N], 0 when it is @[pb: '-'], which keeps the
// field off the wire, and num for any other: a field without one is numbered the way V
// numbers enum values, one past the field before it. The attribute comes as `pb` and its
// argument, or whole in name.
fn field_number(name string, arg string, num int) int {
	s := if name == 'pb' {
		arg
	} else if name.starts_with('pb:') {
		unsafe { tos(name.str + 3, name.len - 3) }
	} else {
		''
	}
	if s.len == 0 {
		return num
	}
	mut n := 0
	for d in s {
		if d >= `0` && d <= `9` {
			n = n * 10 + int(d - `0`)
		} else if d != ` ` {
			return 0 // '-', or anything that is not a number
		}
	}
	return n
}

// field_value writes one field unless it holds its default (proto3 leaves those out);
// a message field is always written.
fn field_value[T](mut out []u8, num int, val T) bool {
	$if T.unaliased_typ is []u8 {
		if val.len > 0 {
			_ = record(mut out, num, val)
		}
	} $else $if T.unaliased_typ is $array {
		_ = repeated(mut out, num, val)
	} $else $if T.unaliased_typ is $struct {
		_ = record(mut out, num, val)
	} $else $if T.unaliased_typ is string {
		s := string(val) // `string(val).len` compiles to invalid C on V 0.5.2
		if s.len > 0 {
			_ = record(mut out, num, val)
		}
	} $else $if T.unaliased_typ is bool {
		if bool(val) {
			_ = record(mut out, num, val)
		}
	} $else $if T.unaliased_typ is $enum {
		if int(val) != 0 {
			_ = record(mut out, num, val)
		}
	} $else $if T.unaliased_typ is f32 {
		// proto3 omits +0.0 but keeps -0.0; `val != 0` drops both.
		if math.f32_bits(f32(val)) != 0 {
			_ = record(mut out, num, val)
		}
	} $else $if T.unaliased_typ is f64 {
		if math.f64_bits(f64(val)) != 0 {
			_ = record(mut out, num, val)
		}
	} $else {
		if val != 0 {
			_ = record(mut out, num, val)
		}
	}
	return true
}

// record writes the field's tag and its value, default or not (an item of a repeated field).
fn record[T](mut out []u8, num int, val T) bool {
	_ = varint(mut out, u64(num) << 3 | u64(wire_type[T]()))
	$if T.unaliased_typ is []u8 {
		_ = varint(mut out, u64(val.len))
		_ = put_many(mut out, val.data, val.len)
	} $else $if T.unaliased_typ is string {
		s := string(val)
		_ = varint(mut out, u64(s.len))
		_ = put_many(mut out, s.str, s.len)
	} $else $if T.unaliased_typ is $struct {
		_ = nested(mut out, val)
	} $else {
		_ = scalar(mut out, val)
	}
	return true
}

// scalar writes a number, bool or enum without its tag.
fn scalar[T](mut out []u8, val T) bool {
	$if T.unaliased_typ is bool {
		_ = put(mut out, if bool(val) { u8(1) } else { u8(0) })
	} $else $if T.unaliased_typ is $enum {
		_ = varint(mut out, u64(i64(int(val))))
	} $else $if T.unaliased_typ is f32 {
		_ = fixed(mut out, u64(math.f32_bits(f32(val))), 4)
	} $else $if T.unaliased_typ is f64 {
		_ = fixed(mut out, math.f64_bits(f64(val)), 8)
	} $else $if T.unaliased_typ is u64 {
		_ = varint(mut out, u64(val))
	} $else $if T.unaliased_typ is u32 || T.unaliased_typ is u16 || T.unaliased_typ is u8 {
		_ = varint(mut out, u64(val))
	} $else $if T.unaliased_typ is $int {
		// a negative int32 goes out sign-extended, ten bytes, as protobuf's int32 does
		_ = varint(mut out, u64(i64(val)))
	} $else {
		$compile_error('viltrum.protobuf: unsupported field type')
	}
	return true
}

// repeated writes a repeated field: numbers packed into one record, anything else as a
// record per item.
fn repeated[E](mut out []u8, num int, arr []E) bool {
	if arr.len == 0 {
		return true
	}
	$if E is string || E is []u8 || E is $struct {
		for item in arr {
			_ = record(mut out, num, item)
		}
	} $else {
		mut n := 0
		for item in arr {
			n += scalar_size(item)
		}
		_ = varint(mut out, u64(num) << 3 | u64(wire_len))
		_ = varint(mut out, u64(n))
		for item in arr {
			_ = scalar(mut out, item)
		}
	}
	return true
}

fn scalar_size[T](val T) int {
	$if T.unaliased_typ is f32 {
		return 4
	} $else $if T.unaliased_typ is f64 {
		return 8
	} $else $if T.unaliased_typ is bool {
		return 1
	} $else $if T.unaliased_typ is $enum {
		return varint_size(u64(i64(int(val))))
	} $else $if T.unaliased_typ is u64 || T.unaliased_typ is u32 || T.unaliased_typ is u16 || T.unaliased_typ is u8 {
		return varint_size(u64(val))
	} $else {
		return varint_size(u64(i64(val)))
	}
}

fn wire_type[T]() int {
	$if T.unaliased_typ is f32 {
		return wire_fixed32
	} $else $if T.unaliased_typ is f64 {
		return wire_fixed64
	} $else $if T.unaliased_typ is string || T.unaliased_typ is $array || T.unaliased_typ is $struct {
		return wire_len
	} $else {
		return wire_varint
	}
}

// nested writes a message field's length and body. The length is reserved as one byte,
// enough below 128 bytes; a longer body is moved up to make room for it.
fn nested[T](mut out []u8, val T) bool {
	_ = put(mut out, 0)
	start := out.len
	_ = message(mut out, val)
	n := out.len - start
	extra := varint_size(u64(n)) - 1
	for _ in 0 .. extra {
		_ = put(mut out, 0)
	}
	unsafe { // raw pointer writes into out's reserved bytes
		p := &u8(out.data)
		if extra > 0 {
			C.memmove(p + start + extra, p + start, n)
		}
		mut v := u64(n)
		mut k := start - 1
		for v >= 0x80 {
			p[k] = u8(v) | 0x80
			v >>= 7
			k++
		}
		p[k] = u8(v)
	}
	return true
}

fn decode_message[T](b []u8, start int, end int, mut val T, depth int) bool {
	if depth > max_decode_depth {
		return false
	}
	mut p := start
	for p < end {
		key, q := uvarint(b, p, end)
		if q < 0 || key >> 3 == 0 || key >> 3 > u64(max_i32) {
			return false
		}
		num := int(key >> 3)
		wt := int(key & 7)
		p = q
		mut done := false
		mut next := 1
		$for field in T.fields {
			mut fnum := next
			$if new_int ? {
				$for x in field.attributes {
					fnum = field_number(x.name, x.arg, fnum)
				}
			} $else {
				if field.attrs.len > 0 {
					for x in field.attrs {
						fnum = field_number(x, '', fnum)
					}
				}
			}
			if fnum > 0 {
				next = fnum + 1
			}
			if !done && fnum == num {
				done = true
				mut v := val.$(field.name)
				p = decode_field(b, p, end, wt, mut v, depth)
				val.$(field.name) = v
			}
		}
		if !done {
			p = skip(b, p, end, wt)
		}
		if p < 0 {
			return false
		}
	}
	return true
}

// decode_field reads one field's value at b[p] and returns the offset past it, -1 when
// it is malformed or its wire type does not fit T.
fn decode_field[T](b []u8, p int, end int, wt int, mut v T, depth int) int {
	$if T.unaliased_typ is []u8 {
		q, l := span(b, p, end, wt)
		if q >= 0 {
			v = view(b, q, l)
		}
		return if q < 0 { -1 } else { q + l }
	} $else $if T.unaliased_typ is $array {
		return decode_repeated(b, p, end, wt, mut v, depth)
	} $else $if T.unaliased_typ is string {
		q, l := span(b, p, end, wt)
		if q >= 0 {
			v = unsafe { tos(&u8(b.data) + q, l) } // zero-copy view of b
		}
		return if q < 0 { -1 } else { q + l }
	} $else $if T.unaliased_typ is $struct {
		q, l := span(b, p, end, wt)
		if q < 0 || !decode_message(b, q, q + l, mut v, depth + 1) {
			return -1
		}
		return q + l
	} $else {
		return decode_scalar(b, p, end, wt, mut v)
	}
}

fn decode_scalar[T](b []u8, p int, end int, wt int, mut v T) int {
	if wt != wire_type[T]() {
		return -1
	}
	$if T.unaliased_typ is f32 {
		if end - p < 4 {
			return -1
		}
		v = math.f32_from_bits(u32(le(b, p, 4)))
		return p + 4
	} $else $if T.unaliased_typ is f64 {
		if end - p < 8 {
			return -1
		}
		v = math.f64_from_bits(le(b, p, 8))
		return p + 8
	} $else {
		x, q := uvarint(b, p, end)
		if q < 0 {
			return -1
		}
		$if T.unaliased_typ is bool {
			v = x != 0
		} $else $if T.unaliased_typ is $enum {
			v = T(int(i32(u32(x))))
		} $else $if T.unaliased_typ is i64 || T.unaliased_typ is u64 {
			v = T(x)
		} $else $if T.unaliased_typ is u32 || T.unaliased_typ is u16 || T.unaliased_typ is u8 {
			v = T(u32(x)) // a wider value is cut to the field, as protobuf does
		} $else $if T.unaliased_typ is $int {
			v = T(i32(u32(x)))
		} $else {
			$compile_error('viltrum.protobuf: unsupported field type')
		}
		return q
	}
}

// decode_repeated adds one item, or with a packed record of numbers every item in it.
fn decode_repeated[E](b []u8, p int, end int, wt int, mut arr []E, depth int) int {
	mut one := E{}
	$if E is string || E is []u8 || E is $struct {
		q := decode_field(b, p, end, wt, mut one, depth)
		if q >= 0 {
			arr << one
		}
		return q
	} $else {
		if wt != wire_len {
			q := decode_scalar(b, p, end, wt, mut one)
			if q >= 0 {
				arr << one
			}
			return q
		}
		q, l := span(b, p, end, wt)
		if q < 0 {
			return -1
		}
		mut k := q
		for k < q + l {
			k = decode_scalar(b, k, q + l, wire_type[E](), mut one)
			if k < 0 {
				return -1
			}
			arr << one
		}
		return k
	}
}

// span reads a length-delimited value's length: where its bytes start and how many.
fn span(b []u8, p int, end int, wt int) (int, int) {
	if wt != wire_len {
		return -1, 0
	}
	l, q := uvarint(b, p, end)
	if q < 0 || l > u64(end - q) {
		return -1, 0
	}
	return q, int(l)
}

// skip steps over a field the message type does not have.
fn skip(b []u8, p int, end int, wt int) int {
	match wt {
		wire_varint {
			_, q := uvarint(b, p, end)
			return q
		}
		wire_fixed64 {
			return if end - p >= 8 { p + 8 } else { -1 }
		}
		wire_fixed32 {
			return if end - p >= 4 { p + 4 } else { -1 }
		}
		wire_len {
			q, l := span(b, p, end, wt)
			return if q < 0 { -1 } else { q + l }
		}
		else {
			return -1 // groups (3, 4) are proto2 only and long deprecated
		}
	}
}

// uvarint reads a varint at b[p]: its value and the offset past it, -1 when it runs
// past end or past ten bytes.
@[direct_array_access]
fn uvarint(b []u8, p int, end int) (u64, int) {
	mut v := u64(0)
	mut s := u32(0)
	mut i := p
	for i < end && i - p < 10 {
		x := b[i]
		v |= u64(x & 0x7f) << s
		i++
		if x < 0x80 {
			return v, i
		}
		s += 7
	}
	return 0, -1
}

// le reads n little-endian bytes at b[p].
@[direct_array_access]
fn le(b []u8, p int, n int) u64 {
	mut v := u64(0)
	for k := n - 1; k >= 0; k-- {
		v = v << 8 | u64(b[p + k])
	}
	return v
}

fn varint_size(v u64) int {
	mut n := 1
	mut x := v
	for x >= 0x80 {
		x >>= 7
		n++
	}
	return n
}

fn varint(mut out []u8, v u64) bool {
	mut x := v
	for x >= 0x80 {
		_ = put(mut out, u8(x) | 0x80)
		x >>= 7
	}
	_ = put(mut out, u8(x))
	return true
}

fn fixed(mut out []u8, v u64, n int) bool {
	for k in 0 .. n {
		_ = put(mut out, u8(v >> (8 * k)))
	}
	return true
}

// view is buf[start..start + len] without the slice flag, so appending to it never
// writes into buf.
fn view(buf []u8, start int, len int) []u8 {
	mut v := unsafe { buf }
	unsafe {
		v.data = &u8(buf.data) + start
		v.len = len
		v.cap = len
		v.flags.clear(.managed)
	}
	return v
}

@[inline]
fn put(mut out []u8, c u8) bool {
	if out.len < out.cap && !out.flags.has(.is_slice) {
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
	if out.len + n <= out.cap && !out.flags.has(.is_slice) {
		unsafe {
			C.memcpy(&u8(out.data) + out.len, p, n)
			out.len += n
		}
	} else {
		unsafe { out.push_many(p, n) }
	}
	return true
}
