module html

import os
import strings

struct LexicalAttributes {
mut:
	current_tag         &Tag = unsafe { nil }
	open_tag            bool
	pending_lt          bool
	open_code           bool
	open_string         int
	open_comment        bool
	open_cdata          bool
	duplicate_attribute bool
	pending_attribute   string
	opened_code_type    string
	line_count          int
	text_after_tag      bool
	text_after_comment  bool
	lexeme_builder      strings.Builder = strings.new_builder(100)
	code_tags           map[string]bool = {
		'script':   true
		'style':    true
		'title':    true
		'textarea': true
	}
}

// Parser is responsible for reading the HTML strings and converting them into a `DocumentObjectModel`.
pub struct Parser {
mut:
	dom                DocumentObjectModel
	lexical_attributes LexicalAttributes = LexicalAttributes{
		current_tag: &Tag{}
	}
	filename           string = 'direct-parse'
	initialized        bool
	tags               []&Tag
	debug_file         os.File
}

// This function is used to add a tag for the parser ignore it's content.
// For example, if you have an html or XML with a custom tag, like `<script>`, using this function,
// like `add_code_tag('script')` will make all `script` tags content be jumped,
// so you still have its content, but will not confuse the parser with it's `>` or `<`.
pub fn (mut parser Parser) add_code_tag(name string) {
	if name.len <= 0 {
		return
	}
	parser.lexical_attributes.code_tags[name] = true
}

@[inline]
fn (parser Parser) builder_str() string {
	return parser.lexical_attributes.lexeme_builder.after(0)
}

fn code_end_tag_start(b &strings.Builder, name string) int {
	mut end := b.len - 1
	for end > 0 && b.byte_at(end - 1) in [u8(` `), `\t`, `\n`, `\r`, `\f`] {
		end--
	}
	start := end - name.len - 2
	if start < 0 || b.byte_at(start) != `<` || b.byte_at(start + 1) != `/` {
		return -1
	}
	if name.is_pure_ascii() {
		for i in 0 .. name.len {
			mut ch := b.byte_at(start + 2 + i)
			if ch >= `A` && ch <= `Z` {
				ch += `a` - `A`
			}
			if ch != name[i] {
				return -1
			}
		}
		return start
	}
	mut tail := []u8{len: end - start}
	for i in 0 .. tail.len {
		tail[i] = b.byte_at(start + i)
	}
	if tail.bytestr().to_lower() == '</${name}' {
		return start
	}
	return -1
}

@[if debug_html ?]
fn (mut parser Parser) print_debug(data string) {
	if data.len > 0 {
		parser.debug_file.writeln(data) or { panic(err) }
	}
}

fn (mut parser Parser) init() {
	if parser.initialized {
		return
	}
	parser.dom = DocumentObjectModel{
		debug_file: parser.debug_file
		root:       &Tag{}
	}
	parser.add_code_tag('')
	parser.tags = []&Tag{}
	parser.dom.close_tags['/!document'] = true
	parser.lexical_attributes.current_tag = &Tag{}
	parser.initialized = true
}

fn (mut parser Parser) reset_document() {
	code_tags := parser.lexical_attributes.code_tags
	parser.lexical_attributes = LexicalAttributes{
		current_tag:    &Tag{}
		lexeme_builder: strings.new_builder(100)
		code_tags:      code_tags
	}
	parser.initialized = false
	parser.init()
}

fn (mut parser Parser) generate_tag() {
	if parser.lexical_attributes.open_tag {
		return
	}
	if parser.lexical_attributes.text_after_comment
		&& parser.lexical_attributes.lexeme_builder.len > 0 {
		parser.lexical_attributes.current_tag.content = parser.builder_str()
		parser.lexical_attributes.lexeme_builder.go_back_to(0)
	}
	if (parser.lexical_attributes.current_tag.name != ''
		&& !parser.lexical_attributes.text_after_comment)
		|| parser.lexical_attributes.current_tag.content.len > 0 {
		parser.tags << parser.lexical_attributes.current_tag
	}
	parser.lexical_attributes.text_after_comment = false
	parser.lexical_attributes.current_tag = &Tag{}
}

fn (mut parser Parser) begin_attribute(name string) {
	parser.lexical_attributes.duplicate_attribute = name in parser.lexical_attributes.current_tag.attributes
	if !parser.lexical_attributes.duplicate_attribute {
		parser.lexical_attributes.current_tag.attributes[name] = ''
	}
}

fn (mut parser Parser) set_attribute_value(value string) {
	name := parser.lexical_attributes.current_tag.last_attribute
	if parser.lexical_attributes.duplicate_attribute {
		parser.lexical_attributes.current_tag.last_attribute = ''
		parser.lexical_attributes.pending_attribute = ''
		return
	}
	decoded := decode_references(value)
	parser.lexical_attributes.current_tag.attributes[name] = decoded
	if name == 'class' {
		for class_name in decoded.split_any('\t\r\n \f') {
			if class_name != '' {
				parser.lexical_attributes.current_tag.class_set.add(class_name)
			}
		}
	}
	parser.lexical_attributes.current_tag.last_attribute = ''
	parser.lexical_attributes.pending_attribute = ''
}

fn (mut parser Parser) start_tag() {
	temp_string := parser.builder_str()
	if parser.lexical_attributes.lexeme_builder.len >= 1 {
		name := parser.lexical_attributes.current_tag.name
		if name.starts_with('/') || is_void_element(name) {
			parser.lexical_attributes.text_after_tag = true
		} else {
			if parser.lexical_attributes.current_tag.name == '' {
				parser.lexical_attributes.current_tag.name = 'text'
				parser.lexical_attributes.current_tag.is_text_node = true
			}
			parser.lexical_attributes.current_tag.content = temp_string // verify later who has this content
		}
	}
	// parser.print_debug(parser.lexical_attributes.current_tag.str())
	parser.lexical_attributes.lexeme_builder.go_back_to(0)
	parser.generate_tag()
	parser.lexical_attributes.open_tag = true

	if parser.lexical_attributes.text_after_tag == true {
		parser.tags << &Tag{
			name:         'text'
			content:      temp_string
			is_text_node: true
		}
		parser.lexical_attributes.text_after_tag = false
	}
}

// split_parse parses the HTML fragment
pub fn (mut parser Parser) split_parse(data string) {
	parser.init()
	data_size := i64(data.len)
	if parser.dom.source_bytes > max_i64 - data_size {
		parser.dom.source_bytes = max_i64
	} else {
		parser.dom.source_bytes += data_size
	}
	for chr in data {
		if parser.lexical_attributes.pending_lt {
			parser.lexical_attributes.pending_lt = false
			if chr.is_letter() || chr in [`!`, `?`, `/`] {
				parser.start_tag()
			} else {
				parser.lexical_attributes.lexeme_builder.write_u8(`<`)
			}
		}
		is_quote := chr == `"` || chr == `'`
		string_code := match chr {
			`"` { 1 }
			`'` { 2 }
			else { 0 }
		}

		if parser.lexical_attributes.open_code { // verify if open_code is complete and handle string code
			parser.lexical_attributes.lexeme_builder.write_u8(chr)
			if parser.lexical_attributes.open_string > 0
				&& parser.lexical_attributes.open_string == string_code {
				parser.lexical_attributes.open_string = 0
			} else if chr == `>` { // code tag is finished
				name := parser.lexical_attributes.opened_code_type
				start := code_end_tag_start(&parser.lexical_attributes.lexeme_builder, name)
				if start >= 0 {
					parser.lexical_attributes.open_code = false
					parser.lexical_attributes.lexeme_builder.go_back_to(start)
					parser.lexical_attributes.current_tag.content = parser.builder_str()
					parser.lexical_attributes.lexeme_builder.go_back_to(0)
					if name in ['title', 'textarea'] {
						parser.generate_tag()
						parser.lexical_attributes.current_tag.name = '/${name}'
						parser.dom.close_tags['/${name}'] = true
					} else {
						parser.lexical_attributes.current_tag.closed = true
						parser.lexical_attributes.current_tag.close_type = .new_tag
						parser.generate_tag()
					}
				}
			}
		} else if parser.lexical_attributes.open_cdata {
			if chr == `>` && parser.builder_str().ends_with(']]') {
				parser.lexical_attributes.lexeme_builder.write_u8(chr)
				parser.lexical_attributes.current_tag.cdata_end = parser.lexical_attributes.lexeme_builder.len
				parser.lexical_attributes.open_cdata = false
			} else {
				parser.lexical_attributes.lexeme_builder.write_u8(chr)
			}
		} else if parser.lexical_attributes.open_comment {
			if chr == `>` && (parser.builder_str().ends_with('--') || parser.builder_str().ends_with('--!')) {
				// parser.print_debug(parser.builder_str() + " >> " + parser.lexical_attributes.line_count.str())
				parser.lexical_attributes.lexeme_builder.go_back_to(0)
				parser.lexical_attributes.open_comment = false
				parser.lexical_attributes.open_tag = false
				parser.lexical_attributes.current_tag = &Tag{
					name:         'text'
					closed:       true
					is_text_node: true
				}
				parser.lexical_attributes.text_after_comment = true
			} else {
				parser.lexical_attributes.lexeme_builder.write_u8(chr)
			}
		} else if parser.lexical_attributes.open_string > 0 {
			if parser.lexical_attributes.open_string == string_code {
				parser.lexical_attributes.open_string = 0
				parser.lexical_attributes.lexeme_builder.write_u8(chr)
				temp_lexeme := parser.builder_str()
				if parser.lexical_attributes.current_tag.last_attribute != '' {
					parser.set_attribute_value(temp_lexeme.substr(1, temp_lexeme.len - 1))
				} else {
					parser.begin_attribute(temp_lexeme.to_lower())
					// parser.print_debug(temp_lexeme)
				}
				parser.lexical_attributes.lexeme_builder.go_back_to(0)
			} else {
				parser.lexical_attributes.lexeme_builder.write_u8(chr)
			}
		} else if parser.lexical_attributes.open_tag {
			if parser.lexical_attributes.lexeme_builder.len == 0 && is_quote {
				parser.lexical_attributes.open_string = string_code
				parser.lexical_attributes.lexeme_builder.write_u8(chr)
			} else if chr == `>` {
				complete_lexeme := parser.builder_str()
				parser.lexical_attributes.current_tag.closed = (parser.lexical_attributes.current_tag.last_attribute == '' && complete_lexeme.len > 0
					&& complete_lexeme[complete_lexeme.len - 1] == `/`)
				if parser.lexical_attributes.current_tag.name == '' {
					parser.lexical_attributes.current_tag.name = complete_lexeme.trim_string_right('/').to_lower()
					parser.lexical_attributes.current_tag.is_element_node = !complete_lexeme.starts_with('/')
				} else if parser.lexical_attributes.current_tag.last_attribute != '' {
					parser.set_attribute_value(complete_lexeme)
				} else if complete_lexeme != '' && complete_lexeme != '/' {
					parser.begin_attribute(complete_lexeme.to_lower())
				}
				parser.lexical_attributes.pending_attribute = ''
				if parser.lexical_attributes.current_tag.name.starts_with('/') {
					parser.dom.close_tags[parser.lexical_attributes.current_tag.name] = true
				}
				if is_void_element(parser.lexical_attributes.current_tag.name) {
					parser.lexical_attributes.current_tag.closed = true
					parser.lexical_attributes.current_tag.close_type = .in_name
				}
				parser.lexical_attributes.open_tag = false
				parser.lexical_attributes.lexeme_builder.go_back_to(0) // if tag name is code
				if !parser.lexical_attributes.current_tag.closed && parser.lexical_attributes.current_tag.name in parser.lexical_attributes.code_tags {
					parser.lexical_attributes.open_code = true
					parser.lexical_attributes.opened_code_type = parser.lexical_attributes.current_tag.name
				}
				// parser.print_debug(parser.lexical_attributes.current_tag.name)
			} else if chr == `=` && parser.lexical_attributes.current_tag.last_attribute != ''
				&& parser.lexical_attributes.lexeme_builder.len > 0 {
				parser.lexical_attributes.lexeme_builder.write_u8(chr)
			} else if chr !in [u8(9), ` `, `=`, `\n`, `\r`, `\f`] {
				parser.lexical_attributes.lexeme_builder.write_u8(chr)
			} else {
				complete_lexeme := parser.builder_str()
				if parser.lexical_attributes.current_tag.name == '' {
					parser.lexical_attributes.current_tag.name = complete_lexeme.to_lower()
					parser.lexical_attributes.current_tag.is_element_node = !complete_lexeme.starts_with('/')
				} else if parser.lexical_attributes.current_tag.last_attribute != '' {
					if complete_lexeme != '' {
						parser.set_attribute_value(complete_lexeme)
					}
				} else if chr == `=` {
					name := if complete_lexeme != '' {
						complete_lexeme.to_lower()
					} else {
						parser.lexical_attributes.pending_attribute
					}
					if name != '' {
						if complete_lexeme != '' { parser.begin_attribute(name) }
						parser.lexical_attributes.current_tag.last_attribute = name
					}
					parser.lexical_attributes.pending_attribute = ''
				} else if complete_lexeme != '' {
					name := complete_lexeme.to_lower()
					parser.begin_attribute(name)
					parser.lexical_attributes.pending_attribute = name
				}
				parser.lexical_attributes.lexeme_builder.go_back_to(0)
			}
			if parser.lexical_attributes.current_tag.name == '' && parser.builder_str() == '![CDATA[' {
				parser.lexical_attributes.lexeme_builder.go_back_to(0)
				parser.lexical_attributes.open_tag = false
				parser.lexical_attributes.open_cdata = true
				parser.lexical_attributes.lexeme_builder.write_string('<![CDATA[')
				// Keep leading CDATA on its element just like ordinary leading text.
				if parser.tags.len > 0 {
					last := parser.tags.last()
					if last.is_element_node && !last.closed && last.content == '' {
						parser.lexical_attributes.current_tag = parser.tags.pop()
					}
				}
			} else if parser.builder_str() == '!--' {
				parser.lexical_attributes.open_comment = true
			}
		} else if chr == `<` {
			parser.lexical_attributes.pending_lt = true
		} else {
			parser.lexical_attributes.lexeme_builder.write_u8(chr)
		}
	}
}

// parse_html parses the given HTML string as a new document. Use split_parse for streaming chunks.
// If a parser resource limit is exceeded, get_dom returns an empty DOM with the reason available from parse_error.
pub fn (mut parser Parser) parse_html(data string) {
	parser.reset_document()
	source_bytes_before_parse := parser.dom.source_bytes
	mut lines := data.split_into_lines()
	for index, line in lines {
		parser.lexical_attributes.line_count++
		// Parser shouldn't replace `\n`, because it may break JS code or text which sticks together.
		// After `split_into_lines()` we need to add `\n` again.
		parser.split_parse(if index < lines.len - 1 { '${line}\n' } else { line })
	}
	data_size := i64(data.len)
	parser.dom.source_bytes = if source_bytes_before_parse > max_i64 - data_size {
		max_i64
	} else {
		source_bytes_before_parse + data_size
	}
	parser.finalize()
	parser.dom.debug_file = parser.debug_file
	parser.dom.construct(parser.tags)
}

// parse_html_checked parses the data and returns an error if nesting exceeds 256 elements or aggregate rebuilt
// `Tag.content` bytes would exceed min(64 MiB, 256 times the input size).
pub fn (mut parser Parser) parse_html_checked(data string) ! {
	parser.parse_html(data)
	dom := parser.get_dom()
	if parse_error := dom.parse_error() {
		return error(parse_error)
	}
}

// finalize flushes pending text and finishes the parsing stage.
@[inline]
pub fn (mut parser Parser) finalize() {
	if parser.lexical_attributes.pending_lt {
		parser.lexical_attributes.lexeme_builder.write_u8(`<`)
		parser.lexical_attributes.pending_lt = false
	}
	if parser.lexical_attributes.open_code {
		if parser.lexical_attributes.opened_code_type !in ['title', 'textarea'] {
			parser.lexical_attributes.current_tag.close_type = .new_tag
		}
		parser.lexical_attributes.current_tag.content = parser.builder_str()
		parser.lexical_attributes.lexeme_builder.go_back_to(0)
		parser.lexical_attributes.open_code = false
	}
	if parser.lexical_attributes.current_tag.cdata_end > 0 && parser.lexical_attributes.current_tag.name == '' {
		parser.lexical_attributes.current_tag.name = 'text'
		parser.lexical_attributes.current_tag.is_text_node = true
	}
	if !parser.lexical_attributes.open_code && !parser.lexical_attributes.open_tag
		&& parser.lexical_attributes.lexeme_builder.len > 0 {
		if parser.lexical_attributes.current_tag.name == ''
			|| parser.lexical_attributes.current_tag.name[0] == `/`
			|| is_void_element(parser.lexical_attributes.current_tag.name) {
			// trailing text after the last tag (or with no tags at all):
			// it belongs to a new text node. Flush the closing tag first
			// so construction attaches the text to the surrounding element.
			parser.generate_tag()
			parser.tags << &Tag{
				name:         'text'
				content:      parser.builder_str()
				is_text_node: true
				text_content: parser.builder_str()
			}
			parser.lexical_attributes.lexeme_builder.go_back_to(0)
		} else {
			// text inside an element that was never closed belongs to it
			parser.lexical_attributes.current_tag.content += parser.builder_str()
			parser.lexical_attributes.lexeme_builder.go_back_to(0)
		}
	}
	parser.generate_tag()
}

// get_dom returns the parser's current DOM representation.
pub fn (mut parser Parser) get_dom() DocumentObjectModel {
	if !parser.dom.constructed {
		parser.finalize()
		parser.dom.construct(parser.tags)
	}
	return parser.dom
}
