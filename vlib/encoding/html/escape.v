module html

import strings

@[params]
pub struct EscapeConfig {
pub:
	quote bool = true
}

@[params]
pub struct UnescapeConfig {
	EscapeConfig
pub:
	// all decodes named and numeric references. Numeric references to zero, surrogates,
	// or values above U+10FFFF become U+FFFD.
	all bool
}

const unescape_seq = ['&amp;', '&', '&lt;', '<', '&gt;', '>']
const unescape_quote_seq = ['&#34;', '"', '&#39;', "'"]

// escape converts special characters in the input, specifically "<", ">", and "&"
// to HTML-safe sequences. If `quote` is set to true (which is default), quotes in
// HTML will also be translated. Both double and single quotes will be affected.
// **Note:** escape() supports funky accents by doing nothing about them. V's UTF-8
// support through `string` is robust enough to deal with these cases.
@[direct_array_access]
pub fn escape(input string, config EscapeConfig) string {
	// Templates call this for every interpolated value, so scan the input once
	// instead of running a `replace_each` pass per sequence list.
	mut extra := 0
	for c in input {
		extra += escape_entity(c, config.quote).len
	}
	if extra == 0 {
		return input.clone()
	}
	mut sb := strings.new_builder(input.len + extra + 1)
	defer {
		unsafe { sb.free() }
	}
	for c in input {
		entity := escape_entity(c, config.quote)
		if entity.len == 0 {
			sb.write_u8(c)
		} else {
			sb.write_string(entity)
		}
	}
	return sb.str()
}

// escape_entity returns the entity that replaces `c`, or an empty string when `c` is kept.
@[inline]
fn escape_entity(c u8, quote bool) string {
	return match c {
		`&` { '&amp;' }
		`<` { '&lt;' }
		`>` { '&gt;' }
		`"` {
			if quote { '&#34;' } else { '' }
		}
		`'` {
			if quote { '&#39;' } else { '' }
		}
		else { '' }
	}
}

// unescape converts entities like "&lt;" to "<". By default it is the converse of `escape`.
// Each entity is decoded once; decoding `&amp;#34;` returns `&#34;`.
// If `all` is set to true, it handles named, numeric, and hex values - for example,
// `'&apos;'`, `'&#39;'`, and `'&#x27;'` then unescape to "'".
// Unknown entities and a trailing `&` are preserved. With `all`, another `&` starts a new
// reference and leaves the interrupted name unchanged. A known name at the end of the input
// can omit its semicolon.
pub fn unescape(input string, config UnescapeConfig) string {
	if config.all {
		return unescape_all(input)
	}
	mut sequences := unescape_seq.clone()
	if config.quote {
		sequences << unescape_quote_seq
	}
	return input.replace_each(sequences)
}

fn unescape_all(input string) string {
	mut result := []rune{}
	runes := input.runes()
	mut i := 0
	for i < runes.len {
		if runes[i] == `&` {
			mut j := i + 1
			// A reference cannot contain `&`, so a stray `&` does not swallow the next entity.
			for j < runes.len && runes[j] != `;` && runes[j] != `&` {
				j++
			}
			terminated := j < runes.len && runes[j] == `;`
			end := if terminated { j + 1 } else { j }
			if !terminated && j < runes.len {
				result << runes[i..end]
			} else if terminated && runes[i + 1] == `#` {
				// Numeric escape sequences (e.g., &#39; or &#x27;)
				if v := unescape_numeric(runes[i + 2..j].string()) {
					result << v
				} else {
					// Leave invalid sequences unchanged
					result << runes[i..end]
				}
			} else {
				// Named entity (e.g., &lt;)
				entity := runes[i + 1..j].string()
				if v := named_references[entity] {
					result << v
				} else {
					// Leave unknown entities unchanged
					result << runes[i..end]
				}
			}
			i = end
		} else {
			result << runes[i]
			i++
		}
	}
	return result.string()
}

fn unescape_numeric(input string) ?rune {
	mut base := u32(10)
	mut start := 0
	if input.len > 0 && (input[0] == `x` || input[0] == `X`) {
		base = 16
		start = 1
	}
	if start == input.len {
		return none
	}
	mut value := u32(0)
	for c in input[start..] {
		mut digit := u32(0)
		if c >= `0` && c <= `9` {
			digit = u32(c - `0`)
		} else if base == 16 && c >= `a` && c <= `f` {
			digit = u32(c - `a`) + 10
		} else if base == 16 && c >= `A` && c <= `F` {
			digit = u32(c - `A`) + 10
		} else {
			return none
		}
		// Stop accumulating out-of-range values while still validating every digit.
		if value <= 0x10ffff {
			value = value * base + digit
		}
	}
	if value == 0 || value > 0x10ffff || (value >= 0xd800 && value <= 0xdfff) {
		return rune(0xfffd)
	}
	if value >= 0x80 && value <= 0x9f {
		// HTML reads these C1 control references as Windows-1252 (`&#150;` is `–`).
		// The five codes that Windows-1252 leaves undefined keep their value (0).
		replacement := windows_1252_c1_references[value - 0x80]
		if replacement != 0 {
			return replacement
		}
	}
	return rune(value)
}

// windows_1252_c1_references maps the numeric references 0x80 to 0x9F to the characters
// that the HTML standard gives them, or to 0 where it keeps the code point.
const windows_1252_c1_references = [rune(0x20ac), 0, 0x201a, 0x0192, 0x201e, 0x2026, 0x2020, 0x2021,
	0x02c6, 0x2030, 0x0160, 0x2039, 0x0152, 0, 0x017d, 0, 0, 0x2018, 0x2019, 0x201c, 0x201d, 0x2022,
	0x2013, 0x2014, 0x02dc, 0x2122, 0x0161, 0x203a, 0x0153, 0, 0x017e, 0x0178]!
