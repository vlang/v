module http1

import strconv
import time

// Typed input in one call, for handlers that would rather not read fields one by one:
//
//	mut issue := NewIssue{}
//	c.read_json(mut issue) or { return }
//
// Each read fills a struct from the request; fields the request leaves out keep the
// values the struct had, so defaults go where it is made. When the request does not
// fit, it answers 400 with what was wrong (`title: expected a string, got int`) and
// returns the error, so the handler only has to return. Nothing here runs unless a
// handler calls it; the strings it fills in are copies, safe to keep after the request.
// The struct is an argument, not a type parameter (`c.read_json[T]()`): V master does
// not resolve an explicit type argument on a method called through an alias such as
// viltrum.Ctx.

// read_json fills out from the JSON body: fields by name or @[json: 'name'], nested
// structs and arrays too (see jsondoc.Value.decode).
pub fn (mut c Context) read_json[T](mut out T) ! {
	v := c.body_json() or {
		c.text(400, 'the body is not JSON')
		return error('the body is not JSON')
	}
	v.decode(mut out) or {
		c.text(400, err.msg())
		return err
	}
}

// read_query fills out's fields from the query string, each from the parameter of its
// name: strings, bools (true, false, 1, 0, on, off), integers, floats, enums by name,
// time.Time as RFC 3339, aliases of these, and options of them (none when the
// parameter is absent). An array field takes every value of a repeated parameter
// (`?tag=a&tag=b`).
pub fn (mut c Context) read_query[T](mut out T) ! {
	c.read_pairs(mut out, .query)!
}

// read_form fills out's fields from a urlencoded or multipart form body, as read_query
// does from the query string.
pub fn (mut c Context) read_form[T](mut out T) ! {
	c.read_pairs(mut out, .form)!
}

// read_params fills out's fields from the route's parameters (`/issues/:id` sets id),
// as read_query does from the query string.
pub fn (mut c Context) read_params[T](mut out T) ! {
	c.read_pairs(mut out, .params)!
}

enum PairSource {
	query
	form
	params
}

// shortcut: fields are matched by their own name and nested structs are not read, as
// urlencoded pairs have no standard nesting; add `a.b=` names when someone needs them.
fn (mut c Context) read_pairs[T](mut out T, src PairSource) ! {
	$for field in T.fields {
		// name, not field.name, in or blocks: V 0.5.2 does not declare field inside them
		name := field.name
		mut skip := false
		$if new_int ? {
			$for x in field.attributes {
				skip = skip || x.name == 'skip'
			}
		} $else {
			skip = 'skip' in field.attrs
		}
		if !skip {
			mut bad := ''
			$if field.typ is $array {
				vals := c.pair_values(src, name)
				if vals.len > 0 {
					bad = list(mut out.$(field.name), vals, name)
				}
			} $else {
				if s := c.pair_first(src, name) {
					$if field.typ is $option {
						mut x := $zero(field.typ.payload_type)
						scalar(mut x, s) or { bad = '${name}: ${err.msg()}' } // cold: an error
						if bad == '' {
							out.$(field.name) = x
						}
					} $else {
						scalar(mut out.$(field.name), s) or { bad = '${name}: ${err.msg()}' } // cold: an error
					}
				}
			}
			if bad != '' {
				c.text(400, bad)
				return error(bad)
			}
		}
	}
}

fn (mut c Context) pair_first(src PairSource, name string) ?string {
	if src == .query {
		return c.query_param(name)
	}
	if src == .form {
		return c.form_value(name)
	}
	return c.param(name)
}

// pair_values is every value of name, in order; a route parameter has one.
fn (mut c Context) pair_values(src PairSource, name string) []string {
	mut vals := []string{} // cold: read_* builds what it returns
	if src == .params {
		if s := c.param(name) {
			vals << s
		}
		return vals
	}
	if src == .query {
		c.all_pairs(mut vals, c.buf, c.head.query.start, c.head.query.start + c.head.query.len,
			name)
	} else {
		ct := c.header('content-type') or { return vals }
		if is_media(ct, 'multipart/form-data') {
			mut it := c.form_parts()
			for {
				p := it.next() or { break }
				if !p.file && p.name == name {
					vals << str_view(p.data, 0, p.data.len)
				}
			}
			return vals
		}
		if is_media(ct, 'application/x-www-form-urlencoded') {
			c.all_pairs(mut vals, c.body_bytes, 0, c.body_bytes.len, name)
		}
	}
	return vals
}

// all_pairs adds every value of name among the urlencoded pairs of src[start..end].
fn (mut c Context) all_pairs(mut vals []string, src []u8, start int, end int, name string) {
	mut i := start
	for {
		vs, ve := c.pair_span(src, i, end, name)
		if vs < 0 {
			return
		}
		vals << c.decoded(src, vs, ve)
		i = ve
	}
}

// list fills out from vals and returns what was wrong, or ''.
fn list[E](mut out []E, vals []string, name string) string {
	mut items := []E{cap: vals.len} // cold: read_* builds what it returns
	for i, s in vals {
		mut x := $zero(E)
		scalar(mut x, s) or { return '${name}[${i}]: ${err.msg()}' } // cold: an error
		items << x
	}
	unsafe {
		out = items // items is new and not kept, so no copy is needed
	}
	return ''
}

fn scalar[T](mut out T, s string) ! {
	// options first: the checks below also hold for them
	$if T is $option || T is $pointer {
		return error('unsupported field type ${T.name}') // cold: an error
	} $else $if T is time.Time {
		out = time.parse_rfc3339(s) or { return error('expected an RFC 3339 time') }
	} $else $if T.unaliased_typ is string {
		// a local first: V casts T(call) by taking the call's address, which clang rejects
		x := s.clone() // cold: read copies, so the value outlives the request
		out = T(x)
	} $else $if T.unaliased_typ is bool {
		out = T(match s {
			'true', '1', 'on' { true }
			'false', '0', 'off' { false }
			else { return error('expected true or false') }
		})
	} $else $if T.unaliased_typ is $int {
		n := parse_i64(s) or { return error('expected an integer') }
		x := T(n)
		if i64(x) != n || (n < 0 && x > 0) {
			return error('integer out of range')
		}
		out = x
	} $else $if T.unaliased_typ is $float {
		out = T(strconv.atof64(s) or { return error('expected a number') })
	} $else $if T is $enum {
		$for member in T.values {
			if member.name == s {
				out = member.value
				return
			}
		}
		return error('unknown value "${s}"') // cold: an error
	} $else {
		return error('unsupported field type ${T.name}') // cold: an error
	}
}
