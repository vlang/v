module von

import math
import os

// encode serializes val to VON text.
pub fn encode[T](val T, opts Options) string {
	$if T !is $struct {
		$compile_error('von.encode: expected struct')
	}
	root := if opts.root != '' { opts.root } else { T.name.all_after_last('.') }
	return encode_document(&Document{
		root:   root
		fields: struct_fields(val)
	})
}

// to_file encodes val and writes it to path.
pub fn to_file[T](path string, val T, opts Options) ! {
	os.write_file(path, encode(val, opts)) or {
		return error('von: cannot write file "${path}": ${err.msg()}')
	}
}

fn struct_fields[T](val T) []Field {
	mut fields := []Field{}
	$for field in T.fields {
		if !has_attr(field.attributes, 'skip') {
			key := attr_arg(field.attributes, 'von') or { field.name }
			$if field.typ is $option {
				opt := val.$(field.name)
				if opt != none {
					fields << Field{
						name:  key
						value: to_value(option_payload(opt))
					}
				}
			} $else {
				fields << Field{
					name:  key
					value: to_value(val.$(field.name))
				}
			}
		}
	}
	return fields
}

fn struct_map[T](val T) map[string]Value {
	mut obj := map[string]Value{}
	for f in struct_fields(val) {
		obj[f.name] = f.value
	}
	return obj
}

fn to_value[T](val T) Value {
	$if T is $struct || T is $enum {
		$for method in T.methods {
			$if method.name == 'to_von' {
				return val.$method()
			}
		}
	}
	$if T is $option {
		if val == none {
			return Value(null)
		}
		return to_value(option_payload(val))
	} $else $if T is string {
		return Value(string(val))
	} $else $if T is bool {
		return Value(bool(val))
	} $else $if T is u64 {
		return Value(u64(val))
	} $else $if T is int || T is i8 || T is i16 || T is i32 || T is i64 || T is u8 || T is u16 || T is u32 || T is uint {
		return Value(i64(val))
	} $else $if T is f32 || T is f64 {
		f := f64(val)
		if !math.is_finite(f) {
			panic('von: cannot encode non-finite float ${f}')
		}
		return Value(f)
	} $else $if T is $enum {
		return Value(i64(int(val)))
	} $else $if T is $array {
		mut arr := []Value{cap: val.len}
		for item in val {
			arr << to_value(item)
		}
		return Value(arr)
	} $else $if T is $map {
		mut obj := map[string]Value{}
		for key, item in val {
			obj['${key}'] = to_value(item)
		}
		return Value(obj)
	} $else $if T is $struct {
		return Value(struct_map(val))
	} $else {
		$compile_error('von.encode: unsupported field type')
	}
}
