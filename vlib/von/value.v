module von

import strings

pub const max_depth = 256

const hex_digits = '0123456789abcdef'

// Error describes a VON parse or decode failure with its source location.
pub struct Error {
pub mut:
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

// Null is the representation of a missing optional value (`null` in VON).
pub struct Null {}

// null is the singleton Null value.
pub const null = Null{}

@[markused]
pub type Value = []Field
	| []Value
	| bool
	| f64
	| i64
	| map[string]Value
	| Null
	| string
	| u64

// Field is one named entry in a VON document or object.
pub struct Field {
pub mut:
	name   string
	value  Value
	line   int
	column int
	// leading_comments are `//` lines appearing before the field.
	leading_comments []string
	// trailing_comment is a `//` comment on the same line as the field's value.
	trailing_comment string
}

// Document holds the root keyword and ordered fields of a parsed VON file.
pub struct Document {
pub mut:
	root   string
	fields []Field
	// header_comments are `//` lines before the root keyword.
	header_comments []string
mut:
	// positions maps dotted setting paths to value token positions.
	positions map[string]Pos
}

// encode_document renders a document to VON text, preserving field comments.
pub fn encode_document(doc &Document) string {
	mut b := strings.new_builder(256)
	for comment in doc.header_comments {
		b.write_string('//')
		b.write_string(comment)
		b.write_string('\n')
	}
	b.write_string(doc.root)
	b.write_string(' {\n')
	write_fields(mut b, doc.fields, 1)
	b.write_string('}')
	return b.str()
}

fn write_indent(mut b strings.Builder, depth int) {
	for _ in 0 .. depth {
		b.write_u8(`\t`)
	}
}

fn write_comment_lines(mut b strings.Builder, comments []string, depth int) {
	for comment in comments {
		write_indent(mut b, depth)
		b.write_string('//')
		b.write_string(comment)
		b.write_string('\n')
	}
}

fn write_fields(mut b strings.Builder, fields []Field, depth int) {
	for field in fields {
		write_comment_lines(mut b, field.leading_comments, depth)
		write_indent(mut b, depth)
		b.write_string(encode_key(field.name))
		b.write_string(': ')
		encode_value(mut b, field.value, depth)
		if field.trailing_comment != '' {
			b.write_string(' //')
			b.write_string(field.trailing_comment)
		}
		b.write_string('\n')
	}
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

fn is_enum_literal(s string) bool {
	return s.len >= 2 && s[0] == `.` && is_plain_ident(s[1..])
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
				if chr < 0x20 || chr == 0x7f {
					out.write_string('\\u00${hex_digits[chr >> 4].ascii_str()}${hex_digits[chr & 0xf].ascii_str()}')
				} else {
					if chr == delim {
						out.write_u8(`\\`)
					}
					out.write_u8(chr)
				}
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

// clone_value returns an independent copy of a Value.
fn clone_value(val Value) Value {
	match val {
		string { return Value(val.clone()) }
		bool, i64, u64, f64 { return val }
		Null { return Value(null) }
		[]Value {
			mut out := []Value{cap: val.len}
			for item in val {
				out << clone_value(item)
			}
			return Value(out)
		}
		[]Field {
			mut out := []Field{cap: val.len}
			for field in val {
				out << Field{
					name:             field.name.clone()
					value:            clone_value(field.value)
					line:             field.line
					column:           field.column
					leading_comments: field.leading_comments.clone()
					trailing_comment: field.trailing_comment.clone()
				}
			}
			return Value(out)
		}
		map[string]Value {
			mut out := map[string]Value{}
			for key, item in val {
				out[key.clone()] = clone_value(item)
			}
			return Value(out.move())
		}
	}
}

fn has_comments(fields []Field) bool {
	for field in fields {
		if field.leading_comments.len > 0 || field.trailing_comment != '' {
			return true
		}
	}
	return false
}

fn render_value_inline(value Value) string {
	mut b := strings.new_builder(64)
	write_value_inline(mut b, value)
	return b.str()
}

fn write_value_inline(mut b strings.Builder, value Value) {
	match value {
		string {
			if is_enum_literal(value) {
				b.write_string(value)
			} else {
				b.write_string(quote_von(value))
			}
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
		Null {
			b.write_string('null')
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
				item := value[key] or { Value('') }
				b.write_string(encode_key(key))
				b.write_string(': ')
				write_value_inline(mut b, item)
			}
			b.write_string(' }')
		}
		[]Field {
			b.write_string('{ ')
			for i, field in value {
				if i > 0 {
					b.write_string(', ')
				}
				b.write_string(encode_key(field.name))
				b.write_string(': ')
				write_value_inline(mut b, field.value)
			}
			b.write_string(' }')
		}
	}
}

fn encode_value(mut b strings.Builder, value Value, depth int) {
	match value {
		[]Field {
			if !has_comments(value) {
				inline := render_value_inline(value)
				if inline.len <= 60 {
					b.write_string(inline)
					return
				}
			}
			b.write_string('{\n')
			write_fields(mut b, value, depth + 1)
			write_indent(mut b, depth)
			b.write_u8(`}`)
		}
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
				item := value[key] or { Value('') }
				write_indent(mut b, depth + 1)
				b.write_string(encode_key(key))
				b.write_string(': ')
				encode_value(mut b, item, depth + 1)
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
