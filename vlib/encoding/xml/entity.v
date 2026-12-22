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

const entity_expansion_limit_err = 'XML entity expansion exceeds limit.'

@[params]
pub struct UnescapeConfig {
pub:
	entities          map[string]string = default_entities
	max_expanded_size int
}

// unescape_text replaces all entities in the given string with their respective
// original characters or strings. Decimal and hexadecimal character references are also decoded.
// Unknown entities and invalid XML character references return an error.
// See default_entities, which can be overridden.
// When `config.max_expanded_size > 0`, returns an error if the decoded output would exceed that byte size.
pub fn unescape_text(content string, config UnescapeConfig) !string {
	if config.max_expanded_size < 0 {
		return error('Invalid max_expanded_size: must be non-negative.')
	}
	decoded, _ := unescape_text_bounded(content, config.entities, config.max_expanded_size, -1)!
	return decoded
}

fn rune_utf8_byte_len(r rune) int {
	code := u32(r)
	if code < 0x80 {
		return 1
	}
	if code < 0x800 {
		return 2
	}
	if code < 0x10000 {
		return 3
	}
	return 4
}

fn unescape_text_bounded(content string, entities map[string]string, max_output_bytes int, remaining_entity_bytes int) !(string, int) {
	mut buffer := strings.new_builder(content.len)
	mut expanded_entity_bytes := 0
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
					ch := parse_character_reference(entity)!
					ch_len := rune_utf8_byte_len(ch)
					if max_output_bytes > 0 && ch_len > max_output_bytes - buffer.len {
						return error('XML unescaped text exceeds the maximum size of ${max_output_bytes} bytes.')
					}
					buffer.write_rune(ch)
					index += offset
				} else if entity in entities {
					replacement := entities[entity]
					is_dtd_entity := entity !in default_entities
						|| replacement != default_entities[entity]
					if is_dtd_entity && remaining_entity_bytes >= 0
						&& replacement.len > remaining_entity_bytes - expanded_entity_bytes {
						return error(entity_expansion_limit_err)
					}
					if max_output_bytes > 0 && replacement.len > max_output_bytes - buffer.len {
						return error('XML unescaped text exceeds the maximum size of ${max_output_bytes} bytes.')
					}
					buffer.write_string(replacement)
					if is_dtd_entity {
						expanded_entity_bytes += replacement.len
					}
					index += offset
				} else {
					return error('Unknown entity: ' + entity)
				}
			}
			else {
				ch := runes[index]
				if max_output_bytes > 0 && rune_utf8_byte_len(ch) > max_output_bytes - buffer.len {
					return error('XML unescaped text exceeds the maximum size of ${max_output_bytes} bytes.')
				}
				buffer.write_rune(ch)
			}
		}

		index++
	}
	return buffer.str(), expanded_entity_bytes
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
