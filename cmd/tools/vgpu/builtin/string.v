module builtin

// Methods of `string`, `u8`, `rune` and the arrays of them that have no machine
// code sequence of their own. A method `name` of type T is the function T_name with
// the receiver as its first argument: string, u8, rune, bytes ([]u8), runes ([]rune)
// and strings ([]string). Strings have no stored length here, so these bodies read
// the characters with `for` loops instead of indexing them.

fn string_index_(s string, p string) int {
	return s.index(p) or { -1 }
}

fn string_index_after_(s string, p string, start int) int {
	first := if start < 0 { 0 } else { start }
	if first >= s.len {
		return -1
	}
	i := s[first..].index(p) or { return -1 }
	return first + i
}

fn string_index_after(s string, p string, start int) ?int {
	i := string_index_after_(s, p, start)
	if i < 0 {
		return none
	}
	return i
}

fn string_index_u8(s string, c u8) int {
	for i, x in s {
		if x == c {
			return i
		}
	}
	return -1
}

fn string_last_index_u8(s string, c u8) int {
	mut last := -1
	for i, x in s {
		if x == c {
			last = i
		}
	}
	return last
}

fn string_index_any(s string, chars string) int {
	for i, x in s {
		for c in chars {
			if c == x {
				return i
			}
		}
	}
	return -1
}

fn string_contains_u8(s string, c u8) bool {
	return string_index_u8(s, c) >= 0
}

fn string_contains_any(s string, chars string) bool {
	return string_index_any(s, chars) >= 0
}

fn string_contains_only(s string, chars string) bool {
	if chars == '' {
		return false
	}
	for x in s {
		if string_index_u8(chars, x) < 0 {
			return false
		}
	}
	return true
}

fn string_contains_any_substr(s string, substrs []string) bool {
	if substrs.len == 0 {
		return true
	}
	for sub in substrs {
		if s.contains(sub) {
			return true
		}
	}
	return false
}

fn string_count(s string, substr string) int {
	if s == '' || substr == '' {
		return 0
	}
	width := substr.len
	mut rest := s
	mut n := 0
	for {
		i := rest.index(substr) or { break }
		rest = rest[i + width..]
		n++
	}
	return n
}

fn string_split_any(s string, delim string) []string {
	if s == '' {
		return []string{}
	}
	if delim == '' {
		return s.split('')
	}
	delims := delim.runes()
	mut res := []string{}
	mut word := []rune{}
	for r in s.runes() {
		if r in delims {
			res << word.string()
			word = []rune{}
		} else {
			word << r
		}
	}
	if word.len > 0 {
		res << word.string()
	}
	return res
}

// split_words collects the nonempty texts between the bytes of a set:
// space, tab and line feed, and with `all` also \v, \f and \r.
fn split_words(s string, all bool) []string {
	mut res := []string{}
	mut start := -1
	for i, c in s {
		if c == 32 || c == 9 || c == 10 || (all && c >= 11 && c <= 13) {
			if start >= 0 {
				res << s[start..i]
			}
			start = -1
		} else if start < 0 {
			start = i
		}
	}
	if start >= 0 {
		res << s[start..]
	}
	return res
}

fn string_split_by_space(s string) []string {
	return split_words(s, true)
}

fn string_fields(s string) []string {
	return split_words(s, false)
}

fn string_split_once(s string, delim string) ?(string, string) {
	result := s.split_nth(delim, 2)
	if result.len != 2 {
		return none
	}
	return result[0], result[1]
}

fn string_rsplit_once(s string, delim string) ?(string, string) {
	if delim == '' {
		if s.len < 2 {
			return none
		}
		return s[..s.len - 1], s[s.len - 1..]
	}
	i := s.last_index(delim) or { return none }
	return s[..i], s[i + delim.len..]
}

fn string_substr(s string, start int, end int) string {
	if end == max_int || end == 2147483647 {
		return s[start..]
	}
	return s[start..end]
}

fn string_substr_unsafe(s string, start int, end int) string {
	return string_substr(s, start, end)
}

fn string_before(s string, sub string) string {
	return s.all_before(sub)
}

fn string_after(s string, sub string) string {
	return s.all_after_last(sub)
}

fn string_after_char(s string, sub u8) string {
	i := string_index_u8(s, sub)
	if i < 0 {
		return s
	}
	return s[i + 1..]
}

fn string_find_between(s string, start string, end string) string {
	if start == '' {
		return ''
	}
	i := s.index(start) or { return '' }
	val := s[i + start.len..]
	j := val.index(end) or { return '' }
	return val[..j]
}

fn string_replace_once(s string, rep string, with string) string {
	if rep == '' {
		return with + s
	}
	i := s.index(rep) or { return s }
	return s[..i] + with + s[i + rep.len..]
}

// An earlier pair has precedence, and no pair searches the replacements of another one.
fn string_replace_each(s string, vals []string) string {
	if s == '' || vals.len == 0 {
		return s
	}
	if vals.len % 2 != 0 {
		eprintln('string.replace_each(): odd number of strings')
		return s
	}
	mut texts := [s]
	mut replaced := [false]
	mut pair := 0
	for pair < vals.len {
		rep := vals[pair]
		with := vals[pair + 1]
		pair += 2
		if rep == '' || !s.contains(rep) {
			continue
		}
		mut next := []string{}
		mut flags := []bool{}
		for i, text in texts {
			if replaced[i] {
				next << text
				flags << true
				continue
			}
			for j, part in text.split(rep) {
				if j > 0 {
					next << with
					flags << true
				}
				next << part
				flags << false
			}
		}
		texts = next.clone()
		replaced = flags.clone()
	}
	return texts.join('')
}

fn string_repeat(s string, count int) string {
	if count <= 0 || s == '' {
		return ''
	}
	// Double the text, and join the powers of two that make up the count.
	mut res := ''
	mut part := s
	mut n := count
	for {
		if n % 2 == 1 {
			res += part
		}
		n = n / 2
		if n == 0 {
			break
		}
		part += part
	}
	return res
}

fn string_limit(s string, max int) string {
	if max <= 0 {
		return ''
	}
	u := s.runes()
	if u.len <= max {
		return s
	}
	return u[0..max].string()
}

fn string_str(s string) string {
	return s
}

fn string_is_lower(s string) bool {
	mut found := false
	for c in s {
		if c >= `A` && c <= `Z` {
			return false
		}
		if c >= `a` && c <= `z` {
			found = true
		}
	}
	return found
}

fn string_is_upper(s string) bool {
	mut found := false
	for c in s {
		if c >= `a` && c <= `z` {
			return false
		}
		if c >= `A` && c <= `Z` {
			found = true
		}
	}
	return found
}

fn string_is_capital(s string) bool {
	for i, c in s {
		if (c >= `A` && c <= `Z`) != (i == 0) {
			return false
		}
	}
	return s != ''
}

fn string_starts_with_capital(s string) bool {
	return s != '' && s[0].is_capital()
}

fn string_capitalize(s string) string {
	if s == '' {
		return ''
	}
	r := s.runes()
	return r[0].str().to_upper() + r[1..].string()
}

fn string_uncapitalize(s string) string {
	if s == '' {
		return ''
	}
	r := s.runes()
	return r[0].str().to_lower() + r[1..].string()
}

fn string_title(s string) string {
	mut words := []string{}
	for word in s.split(' ') {
		words << string_capitalize(word)
	}
	return words.join(' ')
}

fn string_is_int(s string) bool {
	mut digit := false
	for i, c in s {
		if c >= `0` && c <= `9` {
			digit = true
		} else if i > 0 || (c != `-` && c != `+`) {
			return false
		}
	}
	return digit
}

fn string_is_blank(s string) bool {
	for c in s {
		if !c.is_space() {
			return false
		}
	}
	return true
}

fn string_is_ascii(s string) bool {
	for c in s {
		if c < ` ` || c > `~` {
			return false
		}
	}
	return true
}

fn string_is_pure_ascii(s string) bool {
	for c in s {
		if c >= 128 {
			return false
		}
	}
	return true
}

fn string_is_identifier(s string) bool {
	for i, c in s {
		if !(c.is_letter() || c == `_` || (i > 0 && c.is_digit())) {
			return false
		}
	}
	return s != ''
}

fn string_indent_width(s string) int {
	for i, c in s {
		if !c.is_space() {
			return i
		}
	}
	return 0
}

fn string_hash(s string) int {
	mut h := u32(0)
	for c in s {
		h = h * 31 + u32(c)
	}
	return int(h)
}

fn string_hex(s string) string {
	return s.bytes().hex()
}

fn string_rpad(s string, value string, times int) string {
	return s + string_repeat(value, times)
}

fn string_lpad(s string, value string, times int) string {
	return string_repeat(value, times) + s
}

fn string_compare(s string, a string) int {
	if s == a {
		return 0
	}
	if s < a {
		return -1
	}
	return 1
}

fn string_match_glob(s string, pattern string) bool {
	name := s.bytes()
	glob := pattern.bytes()
	mut px := 0
	mut nx := 0
	mut next_px := 0
	mut next_nx := 0
	for px < glob.len || nx < name.len {
		if px < glob.len {
			c := glob[px]
			if c == `*` {
				// Match the empty text first, and restart one character later.
				next_px = px
				next_nx = nx + 1
				px++
				continue
			}
			if nx < name.len {
				mut matched := c == `?` || (c != `[` && name[nx] == c)
				if c == `[` {
					mut i := px + 1
					inverted := i < glob.len && glob[i] == `^`
					if inverted {
						i++
					}
					mut inner := false
					for i < glob.len && glob[i] != `]` {
						if glob[i] == name[nx] {
							inner = true
						}
						i++
					}
					matched = i < glob.len && inner != inverted
					if matched {
						px = i
					}
				}
				if matched {
					px++
					nx++
					continue
				}
			}
		}
		if next_nx > 0 && next_nx <= name.len {
			px = next_px
			nx = next_nx
			continue
		}
		return false
	}
	return true
}

fn strings_join_lines(s []string) string {
	return s.join('\n')
}
