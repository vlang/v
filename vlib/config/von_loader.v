module config

import os
import strings
import toml
import von

const hex_digits = '0123456789abcdef'

fn load_config_file(path string, contains_secret bool) !toml.Doc {
	if !path.ends_with('.von') {
		return toml.parse_file(path) or {
			if contains_secret && os.is_file(path) {
				return error('config: cannot read `${path}`: invalid TOML (details redacted: config contains @[secret] fields)')
			}
			return error('config: cannot read `${path}`: ${err.msg()}')
		}
	}
	text := os.read_file(path) or { return von_config_error(path, contains_secret, err.msg()) }
	doc := von.parse(text) or { return von_config_error(path, contains_secret, err.msg()) }
	return toml.parse_text(von_to_toml(&doc)) or {
		return von_config_error(path, contains_secret, err.msg())
	}
}

fn von_config_error(path string, contains_secret bool, detail string) IError {
	if contains_secret && os.is_file(path) {
		return error('config: cannot read `${path}`: invalid VON (details redacted: config contains @[secret] fields)')
	}
	return error('config: cannot read `${path}`: ${detail}')
}

fn von_to_toml(doc &von.Document) string {
	mut b := strings.new_builder(256)
	write_von_fields(mut b, doc.fields, '')
	return b.str()
}

fn toml_key(name string) string {
	if name.len == 0 {
		return '""'
	}
	for c in name.bytes() {
		if !((c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`)
			|| (c >= `0` && c <= `9`) || c == `_` || c == `-`) {
			return toml_quote(name)
		}
	}
	return name
}

fn toml_quote(s string) string {
	mut out := strings.new_builder(s.len + 2)
	out.write_u8(`"`)
	for chr in s.bytes() {
		match chr {
			`\\` { out.write_string('\\\\') }
			`"` { out.write_string('\\"') }
			`\n` { out.write_string('\\n') }
			`\r` { out.write_string('\\r') }
			`\t` { out.write_string('\\t') }
			else {
				if chr < 0x20 || chr == 0x7f {
					out.write_string('\\u00${hex_digits[chr >> 4].ascii_str()}${hex_digits[chr & 0xf].ascii_str()}')
				} else {
					out.write_u8(chr)
				}
			}
		}
	}
	out.write_u8(`"`)
	return out.str()
}

fn is_von_object(v von.Value) bool {
	return match v {
		[]von.Field, map[string]von.Value { true }
		else { false }
	}
}

fn von_fields_to_map(fields []von.Field) map[string]von.Value {
	mut out := map[string]von.Value{}
	for field in fields {
		out[field.name] = field.value
	}
	return out
}

fn von_value_to_toml(v von.Value) string {
	match v {
		string { return toml_quote(v) }
		bool { return if v { 'true' } else { 'false' } }
		i64 { return '${v}' }
		u64 { return '${v}' }
		f64 {
			s := '${v}'
			return if s.contains_any('.eE') { s } else { s + '.0' }
		}
		von.Null { return '' }
		[]von.Value {
			mut parts := []string{}
			for item in v {
				text := von_value_to_toml(item)
				if text != '' {
					parts << text
				}
			}
			return '[${parts.join(', ')}]'
		}
		[]von.Field {
			mut parts := []string{}
			for key, item in von_fields_to_map(v) {
				text := von_value_to_toml(item)
				if text != '' {
					parts << '${toml_key(key)} = ${text}'
				}
			}
			return '{ ${parts.join(', ')} }'
		}
		map[string]von.Value {
			mut parts := []string{}
			for key, item in v {
				text := von_value_to_toml(item)
				if text != '' {
					parts << '${toml_key(key)} = ${text}'
				}
			}
			return '{ ${parts.join(', ')} }'
		}
	}
}

fn write_von_fields(mut b strings.Builder, fields []von.Field, prefix string) {
	for field in fields {
		if is_von_object(field.value) || field.value is von.Null {
			continue
		}
		text := von_value_to_toml(field.value)
		if text == '' {
			continue
		}
		b.write_string('${toml_key(field.name)} = ${text}\n')
	}
	for field in fields {
		table_path := if prefix == '' {
			toml_key(field.name)
		} else {
			'${prefix}.${toml_key(field.name)}'
		}
		match field.value {
			[]von.Value {
				for item in field.value {
					if item is []von.Field {
						b.write_string('[[${table_path}]]\n')
						write_von_fields(mut b, item, table_path)
					}
				}
			}
			else {}
		}
	}
	for field in fields {
		if !is_von_object(field.value) || field.value is []von.Value {
			continue
		}
		table_path := if prefix == '' {
			toml_key(field.name)
		} else {
			'${prefix}.${toml_key(field.name)}'
		}
		b.write_string('[${table_path}]\n')
		match field.value {
			[]von.Field { write_von_fields(mut b, field.value, table_path) }
			map[string]von.Value {
				mut sub := []von.Field{}
				for key, item in field.value {
					sub << von.Field{
						name:   key.clone()
						value:  item
						line:   1
						column: 1
					}
				}
				write_von_fields(mut b, sub, table_path)
			}
			else {}
		}
	}
}
