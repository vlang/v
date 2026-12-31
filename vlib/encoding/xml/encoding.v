module xml

import strings

fn write_indent(mut builder strings.Builder, indent string, depth int) {
	for _ in 0 .. depth {
		builder.write_string(indent)
	}
}

fn escape_node_text(text string, reverse_entities map[string]string) string {
	escaped := escape_text(text, reverse_entities: reverse_entities)
	mut start := 0
	for start < escaped.len && escaped[start] in [u8(9), 10, 13, 32] {
		start++
	}
	mut end := escaped.len
	for end > start && escaped[end - 1] in [u8(9), 10, 13, 32] {
		end--
	}
	mut builder := strings.new_builder(escaped.len)
	for i, ch in escaped {
		// References protect text edges from trimming and CR from CRLF normalization.
		if ch == `\r` || ((i < start || i >= end) && ch in [u8(9), 10, 32]) {
			builder.write_string('&#${ch};')
		} else {
			builder.write_u8(ch)
		}
	}
	return builder.str()
}

// escape_attribute_value escapes an attribute value. Tab, LF and CR are written as character
// references, as a parser reads them as spaces when they appear literally (XML 1.0 3.3.3).
fn escape_attribute_value(value string) string {
	escaped := escape_text(value)
	if !escaped.contains_any('\t\n\r') {
		return escaped
	}
	return escaped.replace_each(['\t', '&#9;', '\n', '&#10;', '\r', '&#13;'])
}

fn write_pretty_xml_node(mut builder strings.Builder, node XMLNode, original_indent string, depth int, reverse_entities map[string]string) {
	write_indent(mut builder, original_indent, depth)
	builder.write_u8(`<`)
	builder.write_string(node.name)

	for key, value in node.attributes {
		builder.write_u8(` `)
		builder.write_string(key)
		builder.write_string('="')
		builder.write_string(escape_attribute_value(value))
		builder.write_u8(`"`)
	}
	if node.children.len > 0 {
		builder.write_string('>\n')
		mut in_text_run := false
		for child in node.children {
			if child is XMLNode {
				if in_text_run {
					builder.write_u8(`\n`)
					in_text_run = false
				}
				write_pretty_xml_node(mut builder, child, original_indent, depth + 1,
					reverse_entities)
				builder.write_u8(`\n`)
				continue
			}
			// Keep a text run together so formatting cannot add whitespace around controls.
			if !in_text_run {
				write_indent(mut builder, original_indent, depth + 1)
				in_text_run = true
			}
			match child {
				string {
					builder.write_string(escape_node_text(child, reverse_entities))
				}
				XMLComment {
					builder.write_string('<!--')
					builder.write_string(child.text)
					builder.write_string('-->')
				}
				XMLCData {
					builder.write_string('<![CDATA[')
					builder.write_string(child.text)
					builder.write_string(']]>')
				}
				else {}
			}
		}
		if in_text_run {
			builder.write_u8(`\n`)
		}
		write_indent(mut builder, original_indent, depth)
		builder.write_string('</')
		builder.write_string(node.name)
		builder.write_u8(`>`)
	} else {
		builder.write_string('/>')
	}
}

fn write_pretty_dtd_list(mut builder strings.Builder, list []DTDListItem, indent string) bool {
	if list.len == 0 {
		return false
	}

	builder.write_u8(`[`)
	builder.write_u8(`\n`)

	for item in list {
		match item {
			DTDEntity {
				builder.write_string(indent)
				builder.write_string('<!ENTITY ')
				builder.write_string(item.name)
				builder.write_string(' "')
				builder.write_string(item.value.replace('"', '&#34;'))
				builder.write_string('">')
			}
			DTDElement {
				builder.write_string(indent)
				builder.write_string('<!ELEMENT ')
				builder.write_string(item.name)
				if item.keyword != '' {
					builder.write_string(' ' + item.keyword)
				} else {
					builder.write_string(' (')
					builder.write_string(item.definition.join(', '))
					builder.write_string(')' + item.occurrence)
				}
				builder.write_u8(`>`)
			}
		}

		builder.write_u8(`\n`)
	}
	builder.write_u8(`]`)
	return true
}

fn write_pretty_doctype(mut builder strings.Builder, doctype DocumentType, indent string) bool {
	if doctype.external_id != '' {
		builder.write_string('<!DOCTYPE ')
		builder.write_string(doctype.name)
		builder.write_u8(` `)
		builder.write_string(doctype.external_id)
		if doctype.dtd is DocumentTypeDefinition && doctype.dtd.list.len > 0 {
			builder.write_u8(` `)
			write_pretty_dtd_list(mut builder, doctype.dtd.list, indent)
		}
		builder.write_string('>\n')
		return true
	}
	match doctype.dtd {
		string {
			content := doctype.dtd
			if content.len == 0 {
				return false
			}
			builder.write_string('<!DOCTYPE ')
			builder.write_string(doctype.name)
			builder.write_string(' SYSTEM ')
			builder.write_string(content)
			builder.write_string('>\n')
			return true
		}
		DocumentTypeDefinition {
			if doctype.dtd.list.len == 0 {
				return false
			}

			builder.write_string('<!DOCTYPE ')
			builder.write_string(doctype.name)
			builder.write_string(' ')
			write_pretty_dtd_list(mut builder, doctype.dtd.list, indent)
			builder.write_string('>\n')
			return true
		}
	}
}

// pretty_str returns a pretty-printed version of the XML node. It requires the current indentation
// the node is at, the depth of the node in the tree, and a map of reverse entities to use when
// escaping text. Text runs containing comments or CDATA stay together, and significant whitespace
// is preserved with character references.
pub fn (node XMLNode) pretty_str(original_indent string, depth int, reverse_entities map[string]string) string {
	mut builder := strings.new_builder(1024)
	write_pretty_xml_node(mut builder, node, original_indent, depth, reverse_entities)
	return builder.str()
}

fn (list []DTDListItem) pretty_str(indent string) string {
	mut builder := strings.new_builder(1024)
	if !write_pretty_dtd_list(mut builder, list, indent) {
		return ''
	}
	return builder.str()
}

fn (doctype DocumentType) pretty_str(indent string) string {
	mut builder := strings.new_builder(1024)
	if !write_pretty_doctype(mut builder, doctype, indent) {
		return ''
	}
	return builder.str()
}

// pretty_str returns a pretty-printed version of the XML document. It requires the string used to
// indent each level of the document. Significant text whitespace is preserved with character
// references, and comments and CDATA do not add whitespace inside text runs.
pub fn (doc XMLDocument) pretty_str(indent string) string {
	mut document_builder := strings.new_builder(1024)

	document_builder.write_string('<?xml version="')
	document_builder.write_string(doc.version)
	document_builder.write_string('" encoding="')
	document_builder.write_string(doc.encoding)
	document_builder.write_string('"?>\n')

	if write_pretty_doctype(mut document_builder, doc.doctype, indent) {
		document_builder.write_u8(`\n`)
	}
	for comment in doc.comments {
		document_builder.write_string('<!--')
		document_builder.write_string(comment.text)
		document_builder.write_string('-->')
		document_builder.write_u8(`\n`)
	}
	write_pretty_xml_node(mut document_builder, doc.root, indent, 0, doc.parsed_reverse_entities)

	return document_builder.str()
}

// str returns a string representation of the XML document. It uses a 2-space indentation
// to pretty-print the document.
pub fn (doc XMLDocument) str() string {
	return doc.pretty_str('  ')
}
