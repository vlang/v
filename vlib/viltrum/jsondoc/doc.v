module jsondoc

import math
import math.bits

#include <stdlib.h>
#include "@VMODROOT/jsondoc/scan.h"

fn C.strtod(&char, voidptr) f64
fn C.viltrum_json_special16(p &u8) u32

// Kind is what a JSON value is.
pub enum Kind as u8 {
	null
	bool
	int
	float
	string
	array
	object
}

// max_depth is the deepest nesting of arrays and objects parse takes; deeper is refused
// rather than recursed into.
pub const max_depth = 512

// Node is one value. For a string, off and n are where its bytes are (in the source when
// raw, else in strs); for an array or object, where its children are in kids (an
// object's members as key node, value node pairs), how many items or members it has, and
// in num its room in kids once changed (0 from parse: just its children; edit.v). A raw
// float is the decimal parse read: num * 10^i32(off), negative when n is 1.
struct Node {
mut:
	kind Kind
	raw  bool
	n    u32
	off  u32
	num  u64 // bool 0/1, int as i64 bits, float as f64 bits (raw: its decimal digits)
}

// Doc is a parsed JSON document (docs/design/2.x-json-doc.md). Parsing again replaces what
// it held; its arrays keep their capacity, so a warm Doc parses without allocating.
pub struct Doc {
mut:
	src   []u8
	pos   int
	bad   bool
	nodes []Node
	kids  []u32
	tmp   []u32 // children of the containers being parsed
	strs  []u8
}

// Value is one value of a Doc, valid until the Doc parses again (and, for strings read
// without escapes, while the source bytes are).
pub struct Value {
	doc &Doc = unsafe { nil }
	i   u32
}

// parse reads src, a whole JSON text (RFC 8259, strictly), and returns its root value;
// none when src is not JSON. Strings without escapes stay views into src.
pub fn (mut d Doc) parse(src []u8) ?Value {
	d.src = src
	d.pos = 0
	d.bad = false
	unsafe {
		d.nodes.len = 0
		d.kids.len = 0
		d.tmp.len = 0
		d.strs.len = 0
	}
	d.skip_ws()
	root := d.value(0)
	d.skip_ws()
	if d.bad || d.pos != src.len {
		return none
	}
	return Value{
		doc: unsafe { &d }
		i:   root
	}
}

@[direct_array_access; inline]
fn (mut d Doc) skip_ws() {
	for d.pos < d.src.len {
		c := d.src[d.pos]
		if c > ` ` || (c != ` ` && c != `\n` && c != `\r` && c != `\t`) {
			return
		}
		d.pos++
	}
}

// add and kid append in place while there is room: `<<` is a call per value.
@[inline]
fn (mut d Doc) add(n Node) u32 {
	if d.nodes.len < d.nodes.cap {
		unsafe {
			(&Node(d.nodes.data))[d.nodes.len] = n
			d.nodes.len++
		}
	} else {
		d.nodes << n
	}
	return u32(d.nodes.len - 1)
}

@[inline]
fn (mut d Doc) kid(x u32) {
	if d.tmp.len < d.tmp.cap {
		unsafe {
			(&u32(d.tmp.data))[d.tmp.len] = x
			d.tmp.len++
		}
	} else {
		d.tmp << x
	}
}

@[direct_array_access]
fn (mut d Doc) value(depth int) u32 {
	if d.pos >= d.src.len {
		d.bad = true
		return 0
	}
	c := d.src[d.pos]
	match c {
		`{` {
			return d.object(depth + 1)
		}
		`[` {
			return d.array(depth + 1)
		}
		`"` {
			return d.string_node()
		}
		`t` {
			return d.literal('true', .bool, 1)
		}
		`f` {
			return d.literal('false', .bool, 0)
		}
		`n` {
			return d.literal('null', .null, 0)
		}
		else {
			if c == `-` || (c >= `0` && c <= `9`) {
				return d.number()
			}
			d.bad = true
			return 0
		}
	}
}

fn (mut d Doc) literal(word string, kind Kind, num u64) u32 {
	if d.pos + word.len > d.src.len
		|| unsafe { C.memcmp(&u8(d.src.data) + d.pos, word.str, word.len) } != 0 {
		d.bad = true
		return 0
	}
	d.pos += word.len
	return d.add(Node{
		kind: kind
		num:  num
	})
}

@[direct_array_access]
fn (mut d Doc) array(depth int) u32 {
	if depth > max_depth {
		d.bad = true
		return 0
	}
	d.pos++
	mark := d.tmp.len
	d.skip_ws()
	if d.pos < d.src.len && d.src[d.pos] == `]` {
		d.pos++
		return d.close(.array, mark, 0)
	}
	for {
		d.skip_ws()
		x := d.value(depth)
		if d.bad {
			return 0
		}
		d.kid(x)
		d.skip_ws()
		if d.pos >= d.src.len {
			d.bad = true
			return 0
		}
		c := d.src[d.pos]
		d.pos++
		if c == `]` {
			break
		}
		if c != `,` {
			d.bad = true
			return 0
		}
	}
	return d.close(.array, mark, u32(d.tmp.len - mark))
}

@[direct_array_access]
fn (mut d Doc) object(depth int) u32 {
	if depth > max_depth {
		d.bad = true
		return 0
	}
	d.pos++
	mark := d.tmp.len
	d.skip_ws()
	if d.pos < d.src.len && d.src[d.pos] == `}` {
		d.pos++
		return d.close(.object, mark, 0)
	}
	for {
		d.skip_ws()
		if d.pos >= d.src.len || d.src[d.pos] != `"` {
			d.bad = true
			return 0
		}
		k := d.string_node()
		if d.bad {
			return 0
		}
		d.skip_ws()
		if d.pos >= d.src.len || d.src[d.pos] != `:` {
			d.bad = true
			return 0
		}
		d.pos++
		d.skip_ws()
		x := d.value(depth)
		if d.bad {
			return 0
		}
		d.kid(k)
		d.kid(x)
		d.skip_ws()
		if d.pos >= d.src.len {
			d.bad = true
			return 0
		}
		c := d.src[d.pos]
		d.pos++
		if c == `}` {
			break
		}
		if c != `,` {
			d.bad = true
			return 0
		}
	}
	return d.close(.object, mark, u32(d.tmp.len - mark) / 2)
}

// close moves the children gathered since mark into kids and adds their container.
fn (mut d Doc) close(kind Kind, mark int, n u32) u32 {
	off := u32(d.kids.len)
	count := d.tmp.len - mark
	if count > 0 {
		unsafe {
			d.kids.push_many(&u32(d.tmp.data) + mark, count)
			d.tmp.len = mark
		}
	}
	return d.add(Node{
		kind: kind
		n:    n
		off:  off
	})
}

// string_node reads the string at pos (on its opening quote). One without escapes is a
// view into src; one with them is decoded into strs.
@[direct_array_access]
fn (mut d Doc) string_node() u32 {
	start := d.pos + 1
	mut i := start
	for i < d.src.len {
		i = d.plain_end(i)
		if i >= d.src.len {
			break
		}
		c := d.src[i]
		if c == `"` {
			d.pos = i + 1
			return d.add(Node{
				kind: .string
				raw:  true
				n:    u32(i - start)
				off:  u32(start)
			})
		}
		if c == `\\` {
			break
		}
		if c < 0x20 {
			d.bad = true
			return 0
		}
		i++
	}
	if i >= d.src.len {
		d.bad = true
		return 0
	}
	// Decoded text is never longer than its source, so room for the rest of src is room
	// for the whole string: the loop below writes without checking.
	off := d.strs.len
	need := off + d.src.len - start
	if d.strs.cap < need {
		d.strs.grow_cap(need - d.strs.cap) // cold: to the largest body's strings
	}
	p := &u8(d.strs.data)
	mut o := off
	mut run := start // the unescaped bytes from run to i go out in one copy
	for i < d.src.len {
		i = d.plain_end(i)
		if i >= d.src.len {
			break
		}
		c := d.src[i]
		if c != `"` && c != `\\` && c >= 0x20 {
			i++
			continue
		}
		unsafe { vmemcpy(p + o, &u8(d.src.data) + run, i - run) }
		o += i - run
		if c == `"` {
			d.pos = i + 1
			unsafe {
				d.strs.len = o
			}
			return d.add(Node{
				kind: .string
				n:    u32(o - off)
				off:  u32(off)
			})
		}
		if c < 0x20 || i + 1 >= d.src.len {
			break
		}
		e := d.src[i + 1]
		i += 2
		run = i
		mut b := u8(0)
		match e {
			`"`, `\\`, `/` {
				b = e
			}
			`b` {
				b = 0x08
			}
			`f` {
				b = 0x0c
			}
			`n` {
				b = `\n`
			}
			`r` {
				b = `\r`
			}
			`t` {
				b = `\t`
			}
			`u` {
				mut cp := d.hex4(i)
				if cp < 0 {
					break
				}
				i += 4
				if cp >= 0xdc00 && cp <= 0xdfff {
					break // a low surrogate with no high one before it
				}
				if cp >= 0xd800 && cp <= 0xdbff {
					if i + 1 >= d.src.len || d.src[i] != `\\` || d.src[i + 1] != `u` {
						break
					}
					lo := d.hex4(i + 2)
					if lo < 0xdc00 || lo > 0xdfff {
						break
					}
					i += 6
					cp = 0x10000 + (cp - 0xd800) * 1024 + (lo - 0xdc00)
				}
				o += utf8_to(p, o, cp)
				run = i
				continue
			}
			else {
				break
			}
		}

		unsafe {
			p[o] = b
		}
		o++
	}
	d.bad = true
	return 0
}

// plain_end returns where the first quote, backslash or control byte is at or after
// from, or the last eight bytes' start: 16 bytes a turn with SSE2, eight with special8.
// It reads past the string into what follows, never past src.
@[direct_array_access; inline]
fn (d &Doc) plain_end(from int) int {
	mut i := from
	n := d.src.len
	$if amd64 && !tinyc {
		for i + 16 <= n {
			m := C.viltrum_json_special16(unsafe { &u8(d.src.data) + i })
			if m != 0 {
				return i + bits.trailing_zeros_32(m)
			}
			i += 16
		}
	}
	for i + 8 <= n {
		m := special8(unsafe { &u8(d.src.data) + i })
		if m != 0 {
			return i + int(bits.trailing_zeros_64(m) >> 3)
		}
		i += 8
	}
	return i
}

// special8 flags (bit 7 of each byte) which of the eight bytes at p are a quote, a
// backslash or below 0x20: the has-less and has-zero word tests. Bytes above a flagged
// one may be flagged wrongly, never the lowest, so the lowest set bit finds the first
// special byte. string_node skips plain text eight bytes a turn with it.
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

// hex4 reads the four hex digits at i; -1 when they are not.
@[direct_array_access]
fn (d &Doc) hex4(i int) int {
	if i + 4 > d.src.len {
		return -1
	}
	mut v := 0
	for j in i .. i + 4 {
		c := d.src[j]
		h := if c >= `0` && c <= `9` {
			int(c - `0`)
		} else if c >= `a` && c <= `f` {
			int(c - `a`) + 10
		} else if c >= `A` && c <= `F` {
			int(c - `A`) + 10
		} else {
			return -1
		}
		v = v * 16 + h
	}
	return v
}

// utf8_to writes code point cp as UTF-8 at p + o and returns how many bytes it took.
fn utf8_to(p &u8, o int, cp int) int {
	unsafe {
		if cp < 0x80 {
			p[o] = u8(cp)
			return 1
		}
		if cp < 0x800 {
			p[o] = u8(0xc0 | (cp >> 6))
			p[o + 1] = u8(0x80 | (cp & 0x3f))
			return 2
		}
		if cp < 0x10000 {
			p[o] = u8(0xe0 | (cp >> 12))
			p[o + 1] = u8(0x80 | ((cp >> 6) & 0x3f))
			p[o + 2] = u8(0x80 | (cp & 0x3f))
			return 3
		}
		p[o] = u8(0xf0 | (cp >> 18))
		p[o + 1] = u8(0x80 | ((cp >> 12) & 0x3f))
		p[o + 2] = u8(0x80 | ((cp >> 6) & 0x3f))
		p[o + 3] = u8(0x80 | (cp & 0x3f))
		return 4
	}
}

@[inline]
fn is_digit(c u8) bool {
	return c >= `0` && c <= `9`
}

// number reads -?(0|[1-9][0-9]*)(.[0-9]+)?([eE][+-]?[0-9]+)? at pos, gathering its first
// 19 significant digits as it goes. Without a fraction or an exponent it is an int,
// unless it does not fit i64.
@[direct_array_access]
fn (mut d Doc) number() u32 {
	start := d.pos
	n := d.src.len
	mut i := start
	neg := d.src[i] == `-`
	if neg {
		i++
	}
	if i >= n || !is_digit(d.src[i]) {
		d.bad = true
		return 0
	}
	mut m := u64(0) // the first 19 significant digits: below 10^19, so no overflow
	mut nd := 0 // significant digits seen; past 19, m is short of the number
	mut e10 := 0 // m * 10^e10 is the number unless cut
	mut cut := false // a nonzero digit past the first 19 significant ones was dropped
	if d.src[i] == `0` {
		i++
	} else {
		for i < n && is_digit(d.src[i]) {
			if nd < 19 {
				m = m * 10 + u64(d.src[i] - `0`)
			} else {
				e10++
				cut = cut || d.src[i] != `0`
			}
			nd++
			i++
		}
	}
	mut frac := false
	if i < n && d.src[i] == `.` {
		i++
		if i >= n || !is_digit(d.src[i]) {
			d.bad = true
			return 0
		}
		for i < n && is_digit(d.src[i]) {
			c := d.src[i]
			if nd == 0 && c == `0` {
				e10-- // a leading zero
			} else if nd < 19 {
				m = m * 10 + u64(c - `0`)
				nd++
				e10--
			} else {
				nd++
				cut = cut || c != `0`
			}
			i++
		}
		frac = true
	}
	if i < n && (d.src[i] == `e` || d.src[i] == `E`) {
		i++
		mut eneg := false
		if i < n && (d.src[i] == `+` || d.src[i] == `-`) {
			eneg = d.src[i] == `-`
			i++
		}
		if i >= n || !is_digit(d.src[i]) {
			d.bad = true
			return 0
		}
		mut x := 0
		for i < n && is_digit(d.src[i]) {
			if x < 100000 {
				x = x * 10 + int(d.src[i] - `0`)
			}
			i++
		}
		e10 += if eneg { -x } else { x }
		frac = true
	}
	d.pos = i
	if !frac && nd <= 19 {
		limit := if neg { u64(max_i64) + 1 } else { u64(max_i64) }
		if m <= limit {
			x := if neg { -i64(m - 1) - 1 } else { i64(m) }
			return d.add(Node{
				kind: .int
				num:  u64(x)
			})
		}
	}
	sig := if nd > 19 { 19 } else { nd }
	if !cut && e10 >= -340 && sig + e10 <= 308 {
		// kept as the decimal it was read as, m * 10^e10 (below 10^308, so a double holds
		// it): as_f64 rounds it when asked, and the writer prints its digits back. Zeros
		// past 19 digits drop nothing, so what the writer prints is read as the same decimal.
		return d.add(Node{
			kind: .float
			raw:  true
			n:    if neg { u32(1) } else { u32(0) }
			off:  u32(e10)
			num:  m
		})
	}
	mut f := 0.0
	mut exact := false
	if !cut {
		f, exact = decimal_f64(m, e10)
	}
	if !exact {
		f = math.abs(d.strtod(start, i))
	}
	if math.is_inf(f, 0) {
		d.bad = true // past the range of a double
		return 0
	}
	return d.add(Node{
		kind: .float
		num:  math.f64_bits(if neg { -f } else { f })
	})
}

// decimal_f64 is m * 10^e10 rounded to the nearest double; false when it takes strtod.
fn decimal_f64(m u64, e10 int) (f64, bool) {
	if m == 0 {
		return 0.0, true
	}
	if m <= 9007199254740992 && e10 >= -22 && e10 <= 22 {
		// Clinger's fast path: m and 10^|e10| are exact doubles, so one multiplication
		// or division rounds correctly
		return if e10 < 0 { f64(m) / pow10[-e10] } else { f64(m) * pow10[e10] }, true
	}
	return eisel_lemire(m, e10, false)
}

// decimal_node_f64 is the double nearest a float node kept as a decimal.
fn decimal_node_f64(n &Node) f64 {
	e10 := int(i32(n.off))
	mut f, exact := decimal_f64(n.num, e10)
	if !exact {
		s := '${n.num}e${e10}' // cold: past Eisel-Lemire's reach, about one double in 10^4
		f = C.strtod(&char(s.str), unsafe { nil })
	}
	return if n.n == 1 { -f } else { f }
}

const pow10 = [1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14,
	1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22]!

// strtod reads src[s..e], a number checked by number(), as a double: through a copy
// ending in NUL, since src need not end after it.
fn (d &Doc) strtod(s int, e int) f64 {
	n := e - s
	mut tmp := [64]u8{}
	if n < tmp.len {
		unsafe {
			C.memcpy(&tmp[0], &u8(d.src.data) + s, n)
			tmp[n] = 0
			return C.strtod(&char(&tmp[0]), nil)
		}
	}
	mut long := []u8{len: n + 1} // cold: a number of 64 characters or more
	unsafe {
		C.memcpy(long.data, &u8(d.src.data) + s, n)
		return C.strtod(&char(long.data), nil)
	}
}

@[inline]
fn (v Value) node() &Node {
	return unsafe { &Node(v.doc.nodes.data) + v.i }
}

@[inline]
fn (v Value) kid(i u32) Value {
	return Value{
		doc: v.doc
		i:   unsafe { (&u32(v.doc.kids.data))[i] }
	}
}

// kind is what the value is.
pub fn (v Value) kind() Kind {
	return v.node().kind
}

// len is the number of items of an array, members of an object or bytes of a string;
// 0 for anything else.
pub fn (v Value) len() int {
	n := v.node()
	return match n.kind {
		.array, .object, .string { int(n.n) }
		else { 0 }
	}
}

// at is item i of an array; i must be below len.
pub fn (v Value) at(i int) Value {
	n := v.node()
	$if viltrum_debug ? {
		if n.kind != .array || i < 0 || i >= int(n.n) {
			panic('jsondoc: at(${i}) on a ${n.kind} of ${n.n}') // cold: debug builds only
		}
	}
	return v.kid(n.off + u32(i))
}

// key is the name of member i of an object; i must be below len.
pub fn (v Value) key(i int) string {
	n := v.node()
	$if viltrum_debug ? {
		if n.kind != .object || i < 0 || i >= int(n.n) {
			panic('jsondoc: key(${i}) on a ${n.kind} of ${n.n}') // cold: debug builds only
		}
	}
	return v.kid(n.off + 2 * u32(i)).as_string()
}

// value is the value of member i of an object; i must be below len.
pub fn (v Value) value(i int) Value {
	n := v.node()
	$if viltrum_debug ? {
		if n.kind != .object || i < 0 || i >= int(n.n) {
			panic('jsondoc: value(${i}) on a ${n.kind} of ${n.n}') // cold: debug builds only
		}
	}
	return v.kid(n.off + 2 * u32(i) + 1)
}

// get is the value of an object's first member named name; none when it has none or
// is not an object.
pub fn (v Value) get(name string) ?Value {
	n := v.node()
	if n.kind != .object {
		return none
	}
	for i in 0 .. int(n.n) {
		if v.key(i) == name {
			return v.value(i)
		}
	}
	return none
}

// as_string is a string's text (a view, valid as long as the value); '' for anything
// else.
pub fn (v Value) as_string() string {
	n := v.node()
	if n.kind != .string {
		return ''
	}
	base := if n.raw { &u8(v.doc.src.data) } else { &u8(v.doc.strs.data) }
	return unsafe { tos(base + n.off, int(n.n)) }
}

// as_int is an int's value, a float's truncated, 0 for anything else.
pub fn (v Value) as_int() i64 {
	n := v.node()
	return match n.kind {
		.int { i64(n.num) }
		.float { i64(v.as_f64()) }
		else { 0 }
	}
}

// as_f64 is a number's value, 0 for anything else.
pub fn (v Value) as_f64() f64 {
	n := v.node()
	return match n.kind {
		.int {
			f64(i64(n.num))
		}
		.float {
			if n.raw {
				decimal_node_f64(n)
			} else {
				math.f64_from_bits(n.num)
			}
		}
		else {
			0
		}
	}
}

// as_decimal is a float as parse read it: m * 10^e exactly, negative when neg, m below
// 10^19. ok is false for any other value, and for floats not kept that way: made by
// new_float, or read with more than 19 significant digits or at 10^308 and past.
pub fn (v Value) as_decimal() (u64, int, bool, bool) {
	n := v.node()
	if n.kind != .float || !n.raw {
		return 0, 0, false, false
	}
	return n.num, int(i32(n.off)), n.n == 1, true
}

// as_bool is true for true, false for anything else.
pub fn (v Value) as_bool() bool {
	n := v.node()
	return n.kind == .bool && n.num == 1
}

// swap exchanges items i and j of an array; false, changing nothing, when v is not an
// array or i or j is not below its len. It returns a value so that callers can write it
// `_ = v.swap(i, j)`, which V -prod does not pin v around (see jsonenc.encode_into).
pub fn (v Value) swap(i int, j int) bool {
	n := v.node()
	if n.kind != .array || i < 0 || j < 0 || i >= int(n.n) || j >= int(n.n) {
		return false
	}
	unsafe {
		mut k := &u32(v.doc.kids.data) + n.off
		t := k[i]
		k[i] = k[j]
		k[j] = t
	}
	return true
}
