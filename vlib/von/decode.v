module von

import os

struct DecodeCtx {
	positions map[string]Pos
	strict    bool
	path      string
}

// decode parses VON text into T.
pub fn decode[T](text string, opts Options) !T {
	$if T !is $struct {
		$compile_error('von.decode: expected struct')
	}
	doc := parse_document_at(text, '')!
	return decode_document[T](doc, opts, '')
}

// from_file reads a VON file and decodes it into T.
pub fn from_file[T](path string, opts Options) !T {
	contents := os.read_file(path) or {
		return Error{
			path:   path
			line:   1
			column: 1
			detail: 'cannot read file: ${err.msg()}'
		}
	}
	doc := parse_document_at(contents, path)!
	return decode_document[T](doc, opts, path)
}

fn decode_document[T](doc Document, opts Options, path string) !T {
	expected_root := if opts.root != '' { opts.root } else { T.name.all_after_last('.') }
	if doc.root != expected_root {
		return Error{
			path:   path
			line:   1
			column: 1
			detail: 'expected root "${expected_root}", found "${doc.root}"'
		}
	}
	mut fields := map[string]Value{}
	for f in doc.fields {
		fields[f.name] = f.value
	}
	mut result := $zero(T)
	decode_struct(mut result, fields, '', DecodeCtx{
		positions: doc.positions
		strict:    opts.strict
		path:      path
	})!
	return result
}

fn has_attr(attrs []VAttribute, name string) bool {
	for attr in attrs {
		if attr.name.all_after_last('.') == name {
			return true
		}
	}
	return false
}

fn attr_arg(attrs []VAttribute, name string) ?string {
	for attr in attrs {
		if attr.name.all_after_last('.').to_lower() == name.to_lower() && attr.has_arg {
			arg := attr.arg.trim('"\'')
			if arg != '' {
				return arg
			}
		}
	}
	return none
}

fn decode_struct[T](mut dst T, fields map[string]Value, prefix string, ctx DecodeCtx) ! {
	mut used := map[string]bool{}
	$for field in T.fields {
		if has_attr(field.attributes, 'skip') {
			// A skipped key still belongs to the schema, so strict mode accepts it.
			used[attr_arg(field.attributes, 'von') or { field.name }] = true
		} else {
			key := attr_arg(field.attributes, 'von') or { field.name }
			full_key := if prefix == '' { key } else { '${prefix}.${key}' }
			if key in fields {
				used[key] = true
				value := fields[key]
				decode_into(mut dst.$(field.name), value, full_key, ctx)!
			} else if has_attr(field.attributes, 'required') {
				return error_at(ctx.path, position_of(ctx.positions, full_key),
					'missing required field "${full_key}"')
			}
		}
	}
	if ctx.strict {
		for key in fields.keys().sorted() {
			if !used[key] {
				full_key := if prefix == '' { key } else { '${prefix}.${key}' }
				return error_at(ctx.path, position_of(ctx.positions, full_key),
					'unknown field "${full_key}"')
			}
		}
	}
}

fn option_payload[T](val ?T) T {
	return val or { T{} }
}

fn none_value[T](val ?T) ?T {
	_ = val // infers the optional's payload type
	return none
}

fn decode_into[T](mut dst T, value Value, name string, ctx DecodeCtx) ! {
	pos := position_of(ctx.positions, name)
	$if T is $struct || T is $enum {
		$for method in T.methods {
			$if method.name == 'from_von' {
				dst.$method(value)!
				return
			}
		}
	}
	$if T is $option {
		if value is Null {
			dst = none_value(dst)
		} else {
			mut inner := option_payload(dst)
			decode_into(mut inner, value, name, ctx)!
			dst = inner
		}
	} $else $if T is string {
		match value {
			string { dst = value }
			else { return type_error(name, 'string', value, pos, ctx.path) }
		}
	} $else $if T is bool {
		match value {
			bool { dst = value }
			else { return type_error(name, 'bool', value, pos, ctx.path) }
		}
	} $else $if T is int || T is i8 || T is i16 || T is i32 || T is i64 || T is u8 || T is u16 || T is u32 || T is u64 || T is uint {
		decode_int_into(mut dst, value, name, pos, ctx.path)!
	} $else $if T is f32 || T is f64 {
		match value {
			f64 { dst = T(value) }
			i64 { dst = T(value) }
			u64 { dst = T(value) }
			else { return type_error(name, 'number', value, pos, ctx.path) }
		}
	} $else $if T is $enum {
		mut enum_val := i64(0)
		match value {
			i64 { enum_val = value }
			u64 { enum_val = i64(value) }
			else { return type_error(name, 'integer enum value', value, pos, ctx.path) }
		}
		if enum_val < -2147483648 || enum_val > 2147483647 {
			return error_at(ctx.path, pos, '${name}: integer ${enum_val} out of range for enum')
		}
		// Enums are integer-backed in V; the range check above bounds the cast.
		dst = unsafe { T(int(enum_val)) }
	} $else $if T is $array {
		dst = decode_array_value(dst, value, name, ctx)!
	} $else $if T is $map {
		dst = decode_map_value(dst, value, name, ctx)!
	} $else $if T is $struct {
		match value {
			map[string]Value { decode_struct(mut dst, value, name, ctx)! }
			[]Field {
				mut obj := map[string]Value{}
				for field in value {
					obj[field.name] = field.value
				}
				decode_struct(mut dst, obj, name, ctx)!
			}
			else { return type_error(name, 'object', value, pos, ctx.path) }
		}
	} $else {
		$compile_error('von.decode: unsupported field type')
	}
}

fn decode_array_value[T](current []T, value Value, name string, ctx DecodeCtx) ![]T {
	_ = current // infers the element type from the destination field
	mut out := []T{}
	match value {
		[]Value {
			out = []T{cap: value.len}
			for i, item in value {
				mut elem := T{}
				decode_into(mut elem, item, '${name}[${i}]', ctx)!
				out << elem
			}
		}
		else { return type_error(name, 'array', value, position_of(ctx.positions, name), ctx.path) }
	}
	return out
}

fn decode_map_value[K, V](current map[K]V, value Value, name string, ctx DecodeCtx) !map[K]V {
	_ = current // infers key/value types from the destination field
	$if K !is string {
		$compile_error('von: map keys must be string')
	}
	mut out := map[K]V{}
	mut entries := map[string]Value{}
	match value {
		map[string]Value { entries = value }
		[]Field {
			for field in value {
				entries[field.name] = field.value
			}
		}
		else {
			return type_error(name, 'object', value, position_of(ctx.positions, name), ctx.path)
		}
	}
	for key, item in entries {
		mut elem := V{}
		decode_into(mut elem, item, '${name}.${key}', ctx)!
		out[K(key)] = elem
	}
	return out
}

fn int_bounds[T]() (i64, i64) {
	bits := int(sizeof(T)) * 8
	$if T is u8 || T is u16 || T is u32 || T is u64 || T is uint {
		return 0, if bits == 64 { 9223372036854775807 } else { i64((u64(1) << u64(bits)) - 1) }
	} $else {
		if bits == 64 {
			return -9223372036854775807 - 1, 9223372036854775807
		}
		limit := i64(1) << u64(bits - 1)
		return -limit, limit - 1
	}
}

fn decode_int_into[T](mut dst T, value Value, name string, pos Pos, path string) ! {
	$if T is u64 {
		match value {
			i64 {
				if value < 0 {
					return error_at(path, pos, '${name}: integer ${value} out of range for u64')
				}
				dst = u64(value)
			}
			u64 { dst = value }
			else { return type_error(name, 'integer', value, pos, path) }
		}
	} $else {
		mut n := i64(0)
		match value {
			i64 { n = value }
			u64 {
				if value > u64(9223372036854775807) {
					return error_at(path, pos, '${name}: integer ${value} out of range for ${T.name}')
				}
				n = i64(value)
			}
			else { return type_error(name, 'integer', value, pos, path) }
		}
		min_val, max_val := int_bounds[T]()
		if n < min_val || n > max_val {
			return error_at(path, pos, '${name}: integer ${n} out of range for ${T.name}')
		}
		dst = T(n)
	}
}

fn type_error(name string, expected string, value Value, pos Pos, path string) Error {
	actual := match value {
		string { 'string' }
		bool { 'bool' }
		i64 { 'integer' }
		u64 { 'unsigned integer' }
		f64 { 'float' }
		Null { 'null' }
		[]Value { 'array' }
		[]Field { 'object' }
		map[string]Value { 'object' }
	}
	return error_at(path, pos, '${name}: expected ${expected}, got ${actual}')
}

fn error_at(path string, pos Pos, detail string) Error {
	return Error{
		path:   path
		line:   pos.line
		column: pos.column
		detail: detail
	}
}

fn position_of(positions map[string]Pos, name string) Pos {
	return positions[name] or { Pos{1, 1} }
}
