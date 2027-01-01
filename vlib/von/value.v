module von

import strings

pub const max_depth = 256

// Error describes a VON parse or decode failure with its source location.
pub struct Error {
pub:
	path   string
	line   int
	column int
	detail string
}

// msg returns a formatted diagnostic including the path and position.
pub fn (e Error) msg() string {
	location := if e.path != '' {
		'${e.path}:${e.line}:${e.column}'
	} else {
		'${e.line}:${e.column}'
	}
	return 'von: ${location}: ${e.detail}'
}

// code always returns 1 so Error satisfies IError.
pub fn (e Error) code() int {
	return 1
}

// Options selects the expected root keyword and strictness for decode/encode.
@[params]
pub struct Options {
pub:
	root   string
	strict bool
}

// Von declares the `@[von.Von('key')]` custom attribute schema for renamed keys.
@[attribute]
pub struct Von {
pub:
	name string
}

@[markused]
pub type Value = []Value
	| bool
	| f64
	| i64
	| map[string]Value
	| string
	| u64

// Field is one named entry in a VON document or object.
pub struct Field {
pub:
	name   string
	value  Value
	line   int
	column int
}

// Document holds the root keyword and ordered fields of a parsed VON file.
pub struct Document {
pub:
	root   string
	fields []Field
}

// encode_document renders a document to deterministic VON text.
pub fn encode_document(doc Document) string {
	mut b := strings.new_builder(256)
	b.write_string(doc.root)
	b.write_string(' {\n')
	for field in doc.fields {
		b.write_string('\t')
		b.write_string(encode_key(field.name))
		b.write_string(': ')
		encode_value(mut b, field.value, 1)
		b.write_string('\n')
	}
	b.write_string('}')
	return b.str()
}

fn is_plain_ident(name string) bool {
	if name.len == 0 || !(name[0].is_letter() || name[0] == `_`) {
		return false
	}
	for i in 1 .. name.len {
		c := name[i]
		if !(c.is_letter() || c.is_digit() || c == `_`) {
			return false
		}
	}
	return true
}

fn encode_key(name string) string {
	if is_plain_ident(name) {
		return name
	}
	return quote_von(name)
}

fn quote_von(input string) string {
	mut delim := u8(`'`)
	if input.contains_u8(`'`) && !input.contains_u8(`"`) {
		delim = `"`
	}
	mut out := strings.new_builder(input.len + 2)
	out.write_u8(delim)
	for chr in input.bytes() {
		match chr {
			`\\` { out.write_string('\\\\') }
			`\n` { out.write_string('\\n') }
			`\r` { out.write_string('\\r') }
			`\t` { out.write_string('\\t') }
			else {
				if chr == delim {
					out.write_u8(`\\`)
				}
				out.write_u8(chr)
			}
		}
	}
	out.write_u8(delim)
	return out.str()
}

fn format_float(value f64) string {
	s := '${value}'
	if !s.contains_any('.eE') {
		return s + '.0'
	}
	return s
}

fn render_value_inline(value Value) string {
	mut b := strings.new_builder(64)
	write_value_inline(mut b, value)
	return b.str()
}

fn write_value_inline(mut b strings.Builder, value Value) {
	match value {
		string {
			b.write_string(quote_von(value))
		}
		bool {
			b.write_string(if value { 'true' } else { 'false' })
		}
		i64 {
			b.write_string('${value}')
		}
		u64 {
			b.write_string('${value}')
		}
		f64 {
			b.write_string(format_float(value))
		}
		[]Value {
			b.write_u8(`[`)
			for i, item in value {
				if i > 0 {
					b.write_string(', ')
				}
				write_value_inline(mut b, item)
			}
			b.write_u8(`]`)
		}
		map[string]Value {
			b.write_string('{ ')
			for i, key in value.keys().sorted() {
				if i > 0 {
					b.write_string(', ')
				}
				b.write_string(encode_key(key))
				b.write_string(': ')
				write_value_inline(mut b, value[key] or { Value('') })
			}
			b.write_string(' }')
		}
	}
}

fn encode_value(mut b strings.Builder, value Value, depth int) {
	match value {
		[]Value {
			inline := render_value_inline(value)
			if inline.len <= 60 {
				b.write_string(inline)
				return
			}
			b.write_string('[\n')
			for item in value {
				write_indent(mut b, depth + 1)
				encode_value(mut b, item, depth + 1)
				b.write_string(',\n')
			}
			write_indent(mut b, depth)
			b.write_u8(`]`)
		}
		map[string]Value {
			inline := render_value_inline(value)
			if inline.len <= 60 {
				b.write_string(inline)
				return
			}
			b.write_string('{\n')
			for key in value.keys().sorted() {
				write_indent(mut b, depth + 1)
				b.write_string(encode_key(key))
				b.write_string(': ')
				encode_value(mut b, value[key] or { Value('') }, depth + 1)
				b.write_string(',\n')
			}
			write_indent(mut b, depth)
			b.write_u8(`}`)
		}
		else {
			write_value_inline(mut b, value)
		}
	}
}

fn write_indent(mut b strings.Builder, depth int) {
	for _ in 0 .. depth {
		b.write_u8(`\t`)
	}
}
