module xml

import strings

pub const default_entities = {
	'lt':   '<'
	'gt':   '>'
	'amp':  '&'
	'apos': "'"
	'quot': '"'
}

pub const default_entities_reverse = {
	'<': 'lt'
	'>': 'gt'
	'&': 'amp'
	"'": 'apos'
	'"': 'quot'
}

@[params]
pub struct EscapeConfig {
pub:
	reverse_entities map[string]string = default_entities_reverse
}

// escape_text replaces all entities in the given string with their respective
// XML entity strings. See default_entities, which can be overridden.
pub fn escape_text(content string, config EscapeConfig) string {
	mut flattened_entities := []string{cap: 2 * config.reverse_entities.len}

	for target, replacement in config.reverse_entities {
		flattened_entities << target
		flattened_entities << '&' + replacement + ';'
	}

	return content.replace_each(flattened_entities)
}

@[params]
pub struct UnescapeConfig {
pub:
	entities map[string]string = default_entities
	// max_expanded_size caps the decoded output in bytes. 0 means no limit;
	// negative values are rejected.
	max_expanded_size int
}

// EntityExpansion tracks the bytes produced by DTD-declared entities while
// decoding a document. Predefined entities and character references are not
// charged: they cannot amplify.
struct EntityExpansion {
mut:
	used int
	max  int
}

// unescape_text replaces all entities in the given string with their respective
// original characters or strings. Decimal and hexadecimal character references are also decoded.
// Unknown entities and invalid XML character references return an error.
// See default_entities, which can be overridden.
pub fn unescape_text(content string, config UnescapeConfig) !string {
	if config.max_expanded_size < 0 {
		return error('Invalid maximum expanded size: ${config.max_expanded_size}.')
	}
	mut expansion := EntityExpansion{}
	return unescape_text_with_expansion(content, config.entities, config.max_expanded_size,
		mut expansion)
}

// unescape_text_with_expansion decodes entities and charges the bytes produced
// by DTD-declared entities against expansion. A positive max_output caps the
// total decoded length.
fn unescape_text_with_expansion(content string, entities map[string]string, max_output int, mut expansion EntityExpansion) !string {
	mut buffer := strings.new_builder(content.len)
	mut index := 0
	runes := content.runes()
	for index < runes.len {
		match runes[index] {
			`&` {
				mut offset := 1
				mut entity_buf := strings.new_builder(8)
				for index + offset < runes.len && runes[index + offset] != `;` {
					entity_buf.write_rune(runes[index + offset])
					offset++
				}
				// Did we reach the end of the string?
				if index + offset == runes.len {
					return error('Unexpected end of string while parsing entity.')
				}
				// Did we find a valid entity?
				entity := entity_buf.str()
				if entity.starts_with('#') {
					buffer.write_rune(parse_character_reference(entity)!)
					index += offset
				} else if entity in entities {
					replacement := entities[entity]
					if entity !in default_entities {
						if expansion.max > 0 && expansion.used + replacement.len > expansion.max {
							return error('XML entity expansion exceeds the maximum of ${expansion.max} bytes.')
						}
						expansion.used += replacement.len
					}
					if max_output > 0 && buffer.len + replacement.len > max_output {
						return error('XML entity expansion exceeds the maximum expanded size of ${max_output} bytes.')
					}
					buffer.write_string(replacement)
					index += offset
				} else {
					return error('Unknown entity: ' + entity)
				}
			}
			else {
				buffer.write_rune(runes[index])
			}
		}

		if max_output > 0 && buffer.len > max_output {
			return error('XML entity expansion exceeds the maximum expanded size of ${max_output} bytes.')
		}
		index++
	}
	return buffer.str()
}

fn parse_character_reference(entity string) !rune {
	base := if entity.starts_with('#x') { u32(16) } else { u32(10) }
	start := if base == 16 { 2 } else { 1 }
	if entity.len == start {
		return error('Invalid XML character reference: &${entity};')
	}
	mut value := u32(0)
	for ch in entity[start..] {
		digit := match ch {
			`0`...`9` { u32(ch - `0`) }
			`a`...`f` { u32(ch - `a` + 10) }
			`A`...`F` { u32(ch - `A` + 10) }
			else { u32(16) }
		}
		if digit >= base || value > (u32(0x10ffff) - digit) / base {
			return error('Invalid XML character reference: &${entity};')
		}
		value = value * base + digit
	}
	if value !in [u32(9), 10, 13] && !(value >= 0x20 && value <= 0xd7ff)
		&& !(value >= 0xe000 && value <= 0xfffd) && !(value >= 0x10000 && value <= 0x10ffff) {
		return error('Invalid XML character reference: &${entity};')
	}
	return rune(value)
}
