module http1

import math.bits

// Rendering a Template (template_parse.v). Generated per data type at compile time,
// as jsonenc is: fields are found by name with $for, and nothing is allocated; the
// page goes straight into the buffer. Calls are written `_ = f()` for the reason
// jsonenc.encode_into gives (Boehm scope pins).

// render writes the page for data to out.
pub fn (t &Template) render[T](mut out []u8, data T) {
	_ = t.run(mut out, 0, t.ops.len, data)
}

// render answers with the page the template makes of data, as text/html.
pub fn (mut c Context) render[T](status int, t &Template, data T) {
	c.jbuf.len = 0

	_ = t.run(mut c.jbuf, 0, t.ops.len, data)
	_ = c.respond(status, ct_html, c.jbuf.data, c.jbuf.len)
}

// run renders ops[from..to] with val as the current item.
fn (t &Template) run[T](mut out []u8, from int, to int, val T) bool {
	mut i := from
	for i < to {
		match t.ops[i].kind {
			.text {
				_ = put_text(mut out, unsafe { t.text.str + t.ops[i].a }, t.ops[i].n)
				i++
			}
			.var, .raw {
				_ = t.value(mut out, t.ops[i].name, t.ops[i].kind == .var, val)
				i++
			}
			.section, .inverted {
				_ = t.section(mut out, i, val)
				i = t.ops[i].end
			}
		}
	}
	return true
}

// put_text is put with a result, for the call form this file needs (see the top).
@[inline]
fn put_text(mut out []u8, p &u8, n int) bool {
	put(mut out, p, n)
	return true
}

// value writes the field name of val ('.': val itself).
fn (t &Template) value[T](mut out []u8, name string, esc bool, val T) bool {
	if name == '.' {
		_ = put_value(mut out, val, esc)
		return true
	}
	$if T is $struct {
		$for f in T.fields {
			if f.name == name {
				_ = put_value(mut out, val.$(f.name), esc)
			}
		}
	}
	return true
}

// section renders the block opened at ops[i] for the field it names.
fn (t &Template) section[T](mut out []u8, i int, val T) bool {
	inv := t.ops[i].kind == .inverted
	if t.ops[i].name == '.' {
		_ = t.block(mut out, i + 1, t.ops[i].end, inv, val, val)
		return true
	}
	$if T is $struct {
		$for f in T.fields {
			if f.name == t.ops[i].name {
				_ = t.block(mut out, i + 1, t.ops[i].end, inv, val.$(f.name), val)
			}
		}
	}
	return true
}

// block renders ops[a..b] as a section over v, a field of parent: once per item of an
// array, once inside a struct, once in parent when v is true, not empty or not zero.
// inv (a {{^...}} block) renders it in parent when none of those holds.
fn (t &Template) block[V, P](mut out []u8, a int, b int, inv bool, v V, parent P) bool {
	$if V is $array {
		if inv {
			if v.len == 0 {
				_ = t.run(mut out, a, b, parent)
			}
		} else {
			for item in v {
				_ = t.run(mut out, a, b, item)
			}
		}
	} $else $if V.unaliased_typ is bool {
		if bool(v) != inv {
			_ = t.run(mut out, a, b, parent)
		}
	} $else $if V.unaliased_typ is string {
		sv := string(v)
		if (sv.len > 0) != inv {
			_ = t.run(mut out, a, b, parent)
		}
	} $else $if V.unaliased_typ is $int {
		if (v != 0) != inv {
			_ = t.run(mut out, a, b, parent)
		}
	} $else $if V is $struct {
		if !inv {
			_ = t.run(mut out, a, b, v)
		}
	}
	return true
}

// put_value writes a string (escaped when esc is set), a number or a bool; other types
// write nothing.
fn put_value[V](mut out []u8, v V, esc bool) bool {
	$if V.unaliased_typ is string {
		sv := string(v)
		if esc {
			_ = escape_html(mut out, sv)
		} else {
			unsafe { out.push_many(sv.str, sv.len) }
		}
	} $else $if V.unaliased_typ is bool {
		s := if bool(v) { 'true' } else { 'false' }
		unsafe { out.push_many(s.str, s.len) }
	} $else $if V.unaliased_typ is u64 {
		s := u64(v).str() // cold: u64 fields past i64 are rare in pages
		unsafe { out.push_many(s.str, s.len) }
	} $else $if V.unaliased_typ is $int {
		append_int(mut out, i64(v))
	} $else $if V.unaliased_typ is $float {
		s := f64(v).str() // cold: floats in pages are rare
		unsafe { out.push_many(s.str, s.len) }
	}
	return true
}

$if amd64 && !tinyc {
	#include "@VMODROOT/http1/html.h"
}

fn C.viltrum_html16(d voidptr, s voidptr) u32

// escape_html appends s with & < > " ' written as entities: 16 bytes a turn with SSE2,
// copied and looked at in one go, then a byte at a time.
@[direct_array_access]
fn escape_html(mut out []u8, s string) bool {
	if out.flags.has(.is_slice) {
		out = out.clone() // cold: what is behind a slice is not ours to write over
	}
	mut i := 0
	for i < s.len {
		end := if s.len - i > esc_chunk { i + esc_chunk } else { s.len }
		// an entity is at most five bytes, and whole words are written past the end
		need := (end - i) * 5 + 16
		if out.cap - out.len < need {
			unsafe { out.grow_cap(out.cap + need) }
		}
		unsafe {
			mut d := &u8(out.data) + out.len
			$if amd64 && !tinyc {
				for i + 16 <= end {
					m := C.viltrum_html16(d, s.str + i)
					if m == 0 {
						i += 16
						d += 16
						continue
					}
					k := bits.trailing_zeros_32(m)
					e := html_esc[s.str[i + k]]
					C.memcpy(d + k, &html_words[e], 8)
					d += k + html_lens[e]
					i += k + 1
				}
			}
			for i < end {
				e := html_esc[s.str[i]]
				if e == 0 {
					*d = s.str[i]
					d++
				} else {
					C.memcpy(d, &html_words[e], 8)
					d += html_lens[e]
				}
				i++
			}
			out.len = int(d - &u8(out.data))
		}
	}
	return true
}

const esc_chunk = 1024 // bytes of a string escaped behind one capacity check

const html_entities = ['', '&amp;', '&lt;', '&gt;', '&#34;', '&#39;']!

// html_words has the entities padded to eight bytes, written with one store.
const html_words = make_html_words()

const html_lens = [u8(0), 5, 4, 4, 5, 5]!

fn make_html_words() [6]u64 {
	mut t := [6]u64{}
	for i, e in html_entities {
		unsafe { C.memcpy(&t[i], e.str, e.len) }
	}
	return t
}

// html_esc maps a byte to its entity in html_entities, 0 for none.
const html_esc = make_html_esc()

fn make_html_esc() [256]u8 {
	mut t := [256]u8{}
	t[`&`] = 1
	t[`<`] = 2
	t[`>`] = 3
	t[`"`] = 4
	t[`'`] = 5
	return t
}
