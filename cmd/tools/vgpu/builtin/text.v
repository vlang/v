module builtin

// More methods of texts, runes and bytes. See string.v for the naming rules.

fn string_len_utf8(s string) int {
	mut n := 0
	mut i := 0
	for i < s.len {
		c := s[i]
		i += if c < 0xc0 {
			1
		} else if c < 0xe0 {
			2
		} else if c < 0xf0 {
			3
		} else if c < 0xf8 {
			4
		} else {
			1
		}
		n++
	}
	return n
}

fn string_bool(s string) bool {
	return s == 'true' || s == 't'
}

fn string_utf32_code(s string) int {
	if s.len > 4 {
		return 0
	}
	return int(bytes_scalar(s.bytes()))
}

fn bytes_scalar(b []u8) rune {
	runes := b.bytestr().runes()
	if runes.len == 0 {
		return 0
	}
	return if runes.len == 1 { runes[0] } else { rune(0xfffd) }
}

fn bytes_utf8_to_utf32(b []u8) !rune {
	if b.len > 4 {
		return error('attempted to decode too many bytes, utf-8 is limited to four bytes maximum')
	}
	return bytes_scalar(b)
}

fn bytes_byterune(b []u8) !rune {
	return bytes_utf8_to_utf32(b)
}

fn string_replace_char(s string, rep u8, with u8, count int) string {
	if count <= 0 {
		panic('string.replace_char(): tab length too short')
	}
	mut n := 0
	for c in s {
		if c == rep {
			n++
		}
	}
	mut out := []u8{len: s.len + n * (count - 1)}
	mut at := 0
	for c in s {
		if c == rep {
			for _ in 0 .. count {
				out[at] = with
				at++
			}
		} else {
			out[at] = c
			at++
		}
	}
	return out.bytestr()
}

fn string_normalize_tabs(s string, tab_len int) string {
	return string_replace_char(s, `\t`, ` `, tab_len)
}

fn string_expand_tabs(s string, tab_len int) string {
	if tab_len <= 0 {
		return s
	}
	mut parts := []string{}
	mut column := 0
	mut start := 0
	for i, c in s {
		if c == `\t` {
			spaces := tab_len - column % tab_len
			parts << s[start..i]
			parts << string_repeat(' ', spaces)
			column += spaces
			start = i + 1
		} else if c == `\n` || c == `\r` {
			column = 0
		} else if c & 0xc0 != 0x80 {
			column++
		}
	}
	parts << s[start..]
	return parts.join('')
}

fn string_u8_array(s string) []u8 {
	mut text := s.replace('_', '').to_lower_ascii()
	if text.len < 3 {
		return []u8{}
	}
	mut digits := '0123456789abcdef'
	mut base := 16
	mut width := 2
	if text[..2] == '0b' {
		digits = '01'
		base = 2
		width = 8
	} else if text[..2] != '0x' {
		return []u8{}
	}
	text = text[2..]
	if !string_contains_only(text, digits) {
		return []u8{}
	}
	text = string_repeat('0', (width - text.len % width) % width) + text
	mut out := []u8{len: text.len / width}
	for i, c in text {
		digit := if c >= `a` { c - `a` + 10 } else { c - `0` }
		out[i / width] = u8(int(out[i / width]) * base + int(digit))
	}
	return out
}

fn string_rsplit_any(s string, delim string) []string {
	if delim == '' {
		return string_rsplit_nth(s, '', 0)
	}
	delims := delim.runes()
	runes := s.runes()
	mut res := []string{}
	mut end := s.len
	mut at := s.len
	for i := runes.len - 1; i >= 0; i-- {
		size := runes[i].str().len
		at -= size
		if runes[i] in delims {
			res << s[at + size..end]
			end = at
		}
	}
	if end > 0 {
		res << s[..end]
	}
	return res
}

fn string_rsplit(s string, delim string) []string {
	return string_rsplit_nth(s, delim, 0)
}

fn string_rsplit_nth(s string, delim string, nth int) []string {
	mut res := []string{}
	mut end := s.len
	if delim == '' {
		for i := s.len - 1; i >= 0; i-- {
			if s[i] & 0xc0 == 0x80 {
				continue
			}
			if nth > 0 && res.len == nth - 1 {
				res << s[..end]
				break
			}
			res << s[i..end]
			end = i
		}
		return res
	}
	for i := s.len - delim.len; i >= 0; i-- {
		if s[i] != delim[0] || s[i..i + delim.len] != delim {
			continue
		}
		if nth > 0 && res.len == nth - 1 {
			break
		}
		res << s[i + delim.len..end]
		end = i
		i -= delim.len - 1
	}
	if nth < 1 || res.len < nth {
		res << s[..end]
	}
	return res
}

// open_end is the index that stands for the end of a text.
fn open_end(s string, end int) int {
	return if end == max_int || end == 2147483647 { s.len } else { end }
}

fn string_substr_or(s string, start int, end int, fallback string) string {
	stop := open_end(s, end)
	if start < 0 || start > stop || stop > s.len {
		return fallback
	}
	return s[start..stop]
}

fn string_substr_with_check(s string, start int, end int) !string {
	stop := open_end(s, end)
	if start > stop || stop > s.len || start < 0 {
		return error('substr(${start}, ${stop}) out of bounds (len=${s.len})')
	}
	return s[start..stop]
}

// inner_bound is the index in 0 .. length for a bound that counts from the end when negative.
fn inner_bound(index int, length int) int {
	i := if index < 0 { length + index } else { index }
	return if i < 0 {
		0
	} else if i > length {
		length
	} else {
		i
	}
}

fn string_substr_ni(s string, start int, end int) string {
	first := if start < 0 { inner_bound(start, s.len) } else { start }
	last := inner_bound(open_end(s, end), s.len)
	if first > s.len || last < first {
		return ''
	}
	return s[first..last]
}

fn string_is_title(s string) bool {
	mut found := false
	for word in s.split(' ') {
		if word == '' {
			continue
		}
		if !string_is_capital(word) {
			return false
		}
		found = true
	}
	return found
}

fn string_trim_space_left(s string) string {
	return s.trim_left(' \n\t\v\f\r')
}

fn string_trim_space_right(s string) string {
	return s.trim_right(' \n\t\v\f\r')
}

fn string_trim_indexes(s string, cutset string) (int, int) {
	mut left := 0
	mut right := s.len - 1
	mut found := true
	for left < s.len && right >= 0 && found {
		found = false
		if string_index_u8(cutset, s[left]) >= 0 {
			left++
			found = true
		}
		// The left index can pass the last byte.
		if string_index_u8(cutset, s[right]) >= 0 {
			right--
			found = true
		}
		if left > right {
			return 0, 0
		}
	}
	return left, right + 1
}

// prefixed_digits is true for an optional sign, 0, the letter in either case and digits
// below the base.
fn prefixed_digits(s string, letter u8, base u8) bool {
	start := if s.len > 0 && (s[0] == `-` || s[0] == `+`) { 1 } else { 0 }
	if s.len < start + 3 || s[start] != `0` || s[start + 1] | 32 != letter {
		return false
	}
	for c in s[start + 2..] {
		lower := c | 32
		digit := if c >= `0` && c <= `9` {
			c - `0`
		} else if lower >= `a` && lower <= `f` {
			lower - `a` + 10
		} else {
			u8(255)
		}
		if digit >= base {
			return false
		}
	}
	return true
}

fn string_is_oct(s string) bool {
	return prefixed_digits(s, `o`, 8)
}

fn string_is_bin(s string) bool {
	return prefixed_digits(s, `b`, 2)
}

fn string_is_hex(s string) bool {
	return prefixed_digits(s, `x`, 16)
}

fn string_strip_margin(s string) string {
	return string_strip_margin_custom(s, `|`)
}

fn string_strip_margin_custom(s string, del u8) string {
	mut sep := del
	if sep == ` ` || (sep >= 9 && sep <= 13) {
		println('Warning: `strip_margin` cannot use white-space as a delimiter')
		println('    Defaulting to `|`')
		sep = `|`
	}
	mut out := []u8{len: s.len}
	mut n := 0
	mut exhausted := false
	mut last := s.len - 1
	mut start := 0
	mut first := 0
	for first < s.len && s[first] != sep && s[first] != 10 && s[first] != 13 {
		first++
	}
	if first < s.len && s[first] == sep {
		start = first + 1
	}
	for i := start; i < s.len; i++ {
		out[n] = s[i]
		n++
		if s[i] != 10 && s[i] != 13 {
			continue
		}
		if s[i] == 13 && i < s.len - 1 && s[i + 1] == 10 {
			out[n] = s[i + 1]
			n++
			i++
		}
		if !exhausted {
			mut j := i + 1
			for j < s.len && s[j] != sep {
				j++
			}
			if j < s.len {
				i = j
				continue
			}
			exhausted = true
			for last > i && (s[last] == 9 || s[last] == 10 || s[last] == 13 || s[last] == 32) {
				last--
			}
		}
		if i >= last {
			break
		}
	}
	return out[..n].bytestr()
}

fn string_trim_indent(s string) string {
	lines := s.split_into_lines()
	mut indent := max_int
	for line in lines {
		if !string_is_blank(line) {
			width := string_indent_width(line)
			if width < indent {
				indent = width
			}
		}
	}
	mut first := 0
	mut end := lines.len
	if end > 0 && string_is_blank(lines[0]) {
		first++
	}
	if end > first && string_is_blank(lines[end - 1]) {
		end--
	}
	mut out := []string{len: end - first}
	for i in first .. end {
		line := lines[i]
		out[i - first] = if string_is_blank(line) { line } else { line[indent..] }
	}
	return out.join('\n')
}

fn upper_letter(c u8) bool {
	return c >= `A` && c <= `Z`
}

fn lower_letter(c u8) bool {
	return c >= `a` && c <= `z`
}

fn string_camel_to_snake(s string) string {
	if s.len < 2 {
		return s.to_lower_ascii()
	}
	mut out := []u8{len: 2 * s.len + 1}
	mut n := 2
	mut upper := false
	mut boundary := false
	out[0] = if upper_letter(s[0]) { s[0] + 32 } else { s[0] }
	out[1] = if upper_letter(s[1]) { s[1] + 32 } else { s[1] }
	if upper_letter(s[1]) {
		upper = true
		if !upper_letter(s[0]) && s[0] != `_` && s.len > 2 && !upper_letter(s[2]) {
			out[2] = out[1]
			out[1] = `_`
			n = 3
		}
	}
	for i := 2; i < s.len; i++ {
		c := s[i]
		c_upper := upper_letter(c)
		next_lower := i + 1 < s.len && lower_letter(s[i + 1])
		mut before := false
		if c_upper && upper && upper_letter(s[i - 2]) && next_lower {
			if out[n - 1] != `_` {
				out[n] = `_`
				n++
			}
			before = true
		}
		digit := c >= `0` && c <= `9` && upper && !next_lower && i + 2 < s.len
			&& lower_letter(s[i + 2])
		if c != `_`
			&& ((c_upper && !upper) || (!c_upper && upper && upper_letter(s[i - 2]) && !boundary && !digit)) {
			if out[n - 1] != `_` {
				out[n] = `_`
				n++
			}
		}
		out[n] = if c_upper { c + 32 } else { c }
		n++
		upper = c_upper
		boundary = before
	}
	return out[..n].bytestr()
}

fn string_snake_to_camel(s string) string {
	if s.len < 2 {
		return s
	}
	mut out := []u8{len: s.len}
	mut n := 0
	mut first := true
	for c in s {
		if c == `_` {
			first = true
			continue
		}
		out[n] = if first && lower_letter(c) { c - 32 } else { c }
		first = false
		n++
	}
	return out[..n].bytestr()
}

fn string_rfill(s string, value rune, max_len int) string {
	return s + rune_repeat(value, max_len - s.runes().len)
}

fn string_lfill(s string, value rune, max_len int) string {
	return rune_repeat(value, max_len - s.runes().len) + s
}

fn string_format(s string, args ...string) string {
	mut parts := []string{}
	mut start := 0
	mut i := 0
	for i < s.len {
		c := s[i]
		if (c == `{` || c == `}`) && i + 1 < s.len && s[i + 1] == c {
			parts << s[start..i + 1]
			i += 2
			start = i
			continue
		}
		mut j := i + 1
		mut index := 0
		if c == `{` {
			for j < s.len && s[j] >= `0` && s[j] <= `9` {
				digit := int(s[j] - `0`)
				if index > (max_int - digit) / 10 {
					break
				}
				index = index * 10 + digit
				j++
			}
		}
		if c == `{` && j > i + 1 && j < s.len && s[j] == `}` {
			if index < args.len {
				parts << s[start..i]
				parts << args[index]
				start = j + 1
			}
			i = j + 1
			continue
		}
		i++
	}
	parts << s[start..]
	return parts.join('')
}

fn rune_repeat(c rune, count int) string {
	return string_repeat(c.str(), if count < 0 { 0 } else { count })
}

fn rune_bytes(c rune) []u8 {
	return c.str().bytes()
}

fn rune_length_in_bytes(c rune) int {
	code := u32(c)
	if (code >= 0xd800 && code <= 0xdfff) || code > 0x10ffff {
		return -1
	}
	return if code < 0x80 {
		1
	} else if code < 0x800 {
		2
	} else if code < 0x10000 {
		3
	} else {
		4
	}
}

fn u8_repeat(c u8, count int) string {
	return string_repeat(c.ascii_str(), if count < 0 { 0 } else { count })
}

fn u8_str_escaped(c u8) string {
	if c >= 32 && c <= 126 {
		return c.ascii_str()
	}
	letter := match c {
		0 { '0' }
		7 { 'a' }
		8 { 'b' }
		9 { 't' }
		10 { 'n' }
		11 { 'v' }
		12 { 'f' }
		13 { 'r' }
		27 { 'e' }
		else { '' }
	}
	return if letter == '' { '0x' + c.hex() } else { '`\\' + letter + '`' }
}

// compare_strings orders two texts for sort_with_compare().
pub fn compare_strings(a &string, b &string) int {
	return string_compare(*a, *b)
}

fn compare_strings_by_len(left string, right string) int {
	return if left.len < right.len {
		-1
	} else if left.len > right.len {
		1
	} else {
		0
	}
}

fn compare_lower_strings(left string, right string) int {
	return string_compare(left.to_lower(), right.to_lower())
}

fn f64_strg(x f64) string {
	return x.str()
}

fn f32_strg(x f32) string {
	return x.str()
}
