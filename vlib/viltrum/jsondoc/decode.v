module jsondoc

import time

// max_decode_depth bounds the recursion of decode independently of the parser's
// max_depth, since a decoder frame is much larger than a parser frame.
pub const max_decode_depth = 100

// decode fills out from the value, reading what viltrum.jsonenc writes:
//
// - struct fields from object members by name, or the field's @[json: 'name'];
//   @[skip] leaves a field alone, @[required] makes a missing member an error, and an
//   embedded struct reads its fields from the same object;
// - option fields (`?int`, `?Tag`): none for null, else the value;
// - arrays item by item, maps with string or integer keys member by member;
// - enums by name (or the value's @[json: 'name']) or by number;
// - sum types: an object by its `"_type"` member (without one, the first struct
//   variant), any other value by the first variant of its kind;
// - time.Time from RFC 3339 text; strings, numbers and bools as they are, aliases too.
//
// A member that is missing or null leaves its field as it was; an unknown member is
// ignored. The error names where the value did not fit, such as
// `tags[2]: expected a string, got int`. Strings are copied, so out outlives the Doc.
// shortcut: no pointer fields and no @[raw] strings (the Doc keeps no source text);
// add them when someone needs them.
pub fn (v Value) decode[T](mut out T) ! {
	decode_value(v, mut out, '', 0)!
}

fn decode_value[T](v Value, mut out T, path string, depth int) ! {
	if depth > max_decode_depth {
		return error(at(path, 'nesting too deep: ${depth} > ${max_decode_depth}'))
	}
	k := v.kind()
	// options and pointers first: the checks below also hold for them
	$if T is $option || T is $pointer {
		return error(at(path, 'unsupported field type ${T.name}')) // cold: an error
	} $else $if T is time.Time {
		if k != .string {
			return mismatch(path, 'an RFC 3339 time', k)
		}
		out = time.parse_rfc3339(v.as_string()) or {
			return error(at(path, 'expected an RFC 3339 time')) // cold: an error
		}
	} $else $if T.unaliased_typ is string {
		if k != .string {
			return mismatch(path, 'a string', k)
		}
		// a local first: V casts T(call) by taking the call's address, which clang rejects
		s := v.as_string().clone() // cold: decode copies, so the value outlives the Doc
		out = T(s)
	} $else $if T.unaliased_typ is bool {
		if k != .bool {
			return mismatch(path, 'true or false', k)
		}
		out = T(v.as_bool())
	} $else $if T.unaliased_typ is $int {
		if k != .int {
			return mismatch(path, 'an integer', k)
		}
		n := v.as_int()
		x := T(n)
		// it must convert back to the same number, and an unsigned type takes no sign
		if i64(x) != n || (n < 0 && x > 0) {
			return error(at(path, 'integer out of range'))
		}
		out = x
	} $else $if T.unaliased_typ is $float {
		if k != .int && k != .float {
			return mismatch(path, 'a number', k)
		}
		out = T(v.as_f64())
	} $else $if T is $enum {
		decode_enum(v, mut out, path)!
	} $else $if T is $array {
		if k != .array {
			return mismatch(path, 'an array', k)
		}
		decode_array(v, mut out, path, depth)!
	} $else $if T is $map {
		if k != .object {
			return mismatch(path, 'an object', k)
		}
		decode_map(v, mut out, path, depth)!
	} $else $if T is $sumtype {
		decode_sum(v, mut out, path, depth)!
	} $else $if T is $struct {
		if k != .object {
			return mismatch(path, 'an object', k)
		}
		decode_fields(v, mut out, path, depth)!
	} $else {
		return error(at(path, 'unsupported field type ${T.name}')) // cold: an error
	}
}

fn decode_fields[T](v Value, mut out T, path string, depth int) ! {
	$for field in T.fields {
		mut name := ''
		mut required := false
		$if new_int ? {
			mut a := Attrs{
				name: field.name
			}
			$for x in field.attributes {
				a.read(x.name, x.has_arg, x.arg)
			}
			name = if a.skip { '' } else { a.name }
			required = a.required
		} $else {
			name = json_name(field.name, field.attrs)
		}
		$if field.is_embed {
			decode_value(v, mut out.$(field.name), path, depth + 1)!
		} $else {
			if name != '' {
				fpath := if path == '' { name } else { path + '.' + name } // cold: decode is opt-in
				if fv := v.get(name) {
					$if field.typ is $option {
						if fv.kind() == .null {
							out.$(field.name) = none
						} else {
							mut x := $zero(field.typ.payload_type)
							decode_value(fv, mut x, fpath, depth + 1)!
							out.$(field.name) = x
						}
					} $else {
						if fv.kind() != .null {
							decode_value(fv, mut out.$(field.name), fpath, depth + 1)!
						}
					}
				} else {
					$if !new_int ? {
						required = 'required' in field.attrs
					}
					if required {
						return error(at(fpath, 'required')) // cold: an error
					}
				}
			}
		}
	}
}

fn decode_array[E](v Value, mut out []E, path string, depth int) ! {
	n := v.len()
	mut items := []E{cap: n} // cold: decode builds what it returns
	for i in 0 .. n {
		// into a local, not mut items[i]: V 0.5.2 writes a sum type item to a copy
		mut item := $zero(E)
		decode_value(v.at(i), mut item, '${path}[${i}]', depth + 1)! // cold: decode is opt-in
		items << item
	}
	unsafe {
		out = items // items is new and not kept, so no copy is needed
	}
}

// max_decoded_map_keys bounds how many members one object may put into a map when it is
// decoded, so a single object cannot cost the map an unbounded amount of work. Decoding
// large trusted objects into a map? Raise it at build time: `-d viltrum_max_map_keys=<n>`.
pub const max_decoded_map_keys = int($d('viltrum_max_map_keys', 252))

fn decode_map[K, E](v Value, mut out map[K]E, path string, depth int) ! {
	if v.len() > max_decoded_map_keys {
		return error(at(path, 'object has too many keys: ${v.len()} > ${max_decoded_map_keys} (raise -d viltrum_max_map_keys)')) // cold: an error
	}
	mut m := map[K]E{} // cold: decode builds what it returns
	for i in 0 .. v.len() {
		name := v.key(i)
		ipath := if path == '' { name } else { path + '.' + name } // cold: decode is opt-in
		mut item := $zero(E)
		decode_value(v.value(i), mut item, ipath, depth + 1)!
		$if K is string {
			m[name.clone()] = item // cold: decode copies, so the key outlives the Doc
		} $else $if K is $int {
			n :=
				name.parse_int(10, 64) or { return error(at(ipath, 'expected an integer key')) } // cold: an error
			key := K(n)
			if i64(key) != n || (n < 0 && key > 0) {
				return error(at(ipath, 'integer key out of range')) // cold: an error
			}
			m[key] = item
		} $else {
			return error(at(path, 'unsupported map key type ${K.name}')) // cold: an error
		}
	}
	unsafe {
		out = m // m is new and not kept, so no copy is needed
	}
}

fn decode_enum[T](v Value, mut out T, path string) ! {
	k := v.kind()
	if k == .string {
		s := v.as_string()
		$for member in T.values {
			mut name := ''
			$if new_int ? {
				mut a := Attrs{
					name: member.name
				}
				$for x in member.attributes {
					a.read(x.name, x.has_arg, x.arg)
				}
				name = if a.skip { '' } else { a.name }
			} $else {
				name = json_name(member.name, member.attrs)
			}
			if name == s {
				out = member.value
				return
			}
		}
		return error(at(path, 'unknown value "${s}"')) // cold: an error
	}
	if k == .int {
		n := v.as_int()
		$for member in T.values {
			if i64(member.value) == n {
				out = member.value
				return
			}
		}
		return error(at(path, 'unknown value ${n}')) // cold: an error
	}
	return mismatch(path, 'a name', k)
}

// decode_sum picks the variant as jsonenc writes them: a struct with its type name in
// "_type", any other value as it is.
fn decode_sum[T](v Value, mut out T, path string, depth int) ! {
	k := v.kind()
	mut tname := ''
	if k == .object {
		if t := v.get('_type') {
			if t.kind() == .string {
				tname = t.as_string()
			}
		}
	}
	$for variant in T.variants {
		mut x := $zero(variant.typ)
		if fits(x, k, tname) {
			decode_value(v, mut x, path, depth + 1)!
			out = T(x)
			return
		}
	}
	if tname != '' {
		return error(at(path, 'unknown _type "${tname}"')) // cold: an error
	}
	return mismatch(path, 'one of ${T.name}', k) // cold: an error
}

// fits reports whether a value of kind k (and _type tname) is read as a T.
fn fits[T](_ T, k Kind, tname string) bool {
	$if T is time.Time {
		return k == .string
	} $else $if T.unaliased_typ is string {
		return k == .string
	} $else $if T is $enum {
		return k == .string || k == .int
	} $else $if T.unaliased_typ is bool {
		return k == .bool
	} $else $if T.unaliased_typ is $int {
		return k == .int
	} $else $if T.unaliased_typ is $float {
		return k == .int || k == .float
	} $else $if T is $array {
		return k == .array
	} $else $if T is $map {
		return k == .object && tname == ''
	} $else $if T is $struct {
		return k == .object && (tname == '' || tname == short_name(T.name))
	}
	return false
}

// short_name drops the module from a type name, as jsonenc's "_type" does.
fn short_name(s string) string {
	return s.all_after_last('.') // cold: sum types only
}

// Attrs is what the attributes of a struct field, or of an enum's value, say about its
// JSON. jsonenc writes by it and decode reads by it, as x.json2 does.
//
// V has two ways to read them. V 0.5.2 only has .attrs, the attributes as text, which V
// deprecates (vlang/v#31467); .attributes, from 0.5.3 on, allocates an array where it is
// used as a value, but a $for over it is unrolled. `$if new_int ?` tells them apart: V sets
// it from 0.5.3 on.
// shortcut: not on 32-bit targets, which stay on .attrs; drop .attrs along with V 0.5.2.
pub struct Attrs {
pub mut:
	name      string // the key
	skip      bool
	omitempty bool
	required  bool
	keep_null bool // null for none, not left out: required does that too
	raw       bool
}

// read takes one of .attributes.
pub fn (mut a Attrs) read(name string, has_arg bool, arg string) {
	if has_arg && name == 'json' {
		a.skip = a.skip || arg == '-'
		a.name = arg
	} else if name == 'raw' {
		a.raw = true
	} else if name == 'skip' {
		a.skip = true
	} else if name == 'omitempty' {
		a.omitempty = true
	} else if name == 'required' {
		a.required = true
		a.keep_null = true
	} else if name == 'json_null' {
		a.keep_null = true
	} else if name.starts_with('json:') { // @['json: x'] is all name
		a.read('json', true, attr_value(name))
	}
}

// text_attrs and json_name read .attrs, for V 0.5.2 alone: its -prod walks every struct
// whose address is taken, so they build theirs once, at the end.
pub fn text_attrs(name string, attrs []string) Attrs {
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

fn json_name(name string, attrs []string) string {
	mut key := name
	for a in attrs {
		if a == 'skip' {
			return ''
		}
		if a.starts_with('json:') {
			key = a[5..].trim(' ') // cold: attributes, not request data
			if key.len > 1 && (key[0] == `'` || key[0] == `"`) && key[key.len - 1] == key[0] {
				key = key[1..key.len - 1] // cold: attributes, not request data
			}
			if key == '-' {
				return ''
			}
		}
	}
	return key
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

fn mismatch(path string, want string, got Kind) IError {
	return error(at(path, 'expected ${want}, got ${got}')) // cold: an error
}

fn at(path string, msg string) string {
	return if path == '' { msg } else { '${path}: ${msg}' } // cold: an error
}
