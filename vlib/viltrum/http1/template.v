module http1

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
	unsafe {
		c.jbuf.len = 0
	}
	_ = t.run(mut c.jbuf, 0, t.ops.len, data)
	_ = c.respond(status, ct_html, c.jbuf.data, c.jbuf.len)
}

// run renders ops[from..to] with val as the current item.
fn (t &Template) run[T](mut out []u8, from int, to int, val T) bool {
	mut i := from
	for i < to {
		match t.ops[i].kind {
			.text {
				unsafe { out.push_many(t.text.str + t.ops[i].a, t.ops[i].n) }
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

// escape_html appends s with & < > " ' written as entities, the runs between them
// copied whole.
@[direct_array_access]
fn escape_html(mut out []u8, s string) bool {
	mut run := 0
	for k in 0 .. s.len {
		e := html_esc[s[k]]
		if e == 0 {
			continue
		}
		r := html_entities[e]
		unsafe {
			out.push_many(s.str + run, k - run)
			out.push_many(r.str, r.len)
		}
		run = k + 1
	}
	unsafe { out.push_many(s.str + run, s.len - run) }
	return true
}

const html_entities = ['', '&amp;', '&lt;', '&gt;', '&#34;', '&#39;']!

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
