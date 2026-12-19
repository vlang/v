module db

// pg_placeholder_count returns the highest `$n` parameter index used by a
// PostgreSQL query. That is the parameter count PQprepare and PQexecPrepared
// expect: `$1` used twice is still one parameter, while a query that only uses
// `$2` needs two.
//
// Placeholders inside string literals, quoted identifiers, dollar-quoted
// bodies and comments are data, not parameters, so they are skipped.
//
// It does not need libpq and lives outside the `$if db_pg` block so it can be
// tested on hosts without the PostgreSQL client library.
fn pg_placeholder_count(query string) int {
	mut highest := 0
	mut i := 0
	for i < query.len {
		c := query[i]
		if c == `'` {
			i = pg_skip_string(query, i, false)
		} else if c == `"` {
			i = pg_skip_quoted(query, i, `"`)
		} else if c == `-` && i + 1 < query.len && query[i + 1] == `-` {
			i = pg_skip_line_comment(query, i)
		} else if c == `/` && i + 1 < query.len && query[i + 1] == `*` {
			i = pg_skip_block_comment(query, i)
		} else if c == `$` {
			next, param := pg_scan_dollar(query, i)
			i = next
			if param > highest {
				highest = param
			}
		} else if (c == `e` || c == `E`) && i + 1 < query.len && query[i + 1] == `'`
			&& (i == 0 || !pg_is_ident_char(query[i - 1])) {
			// E'...' strings honour backslash escapes; plain '...' strings do not
			// (standard_conforming_strings is on by default).
			i = pg_skip_string(query, i + 1, true)
		} else {
			i++
		}
	}
	return highest
}

fn pg_is_ident_char(c u8) bool {
	return c == `_` || (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`)
}

fn pg_is_dollar_tag_char(c u8) bool {
	return c == `_` || (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`)
}

// pg_skip_string returns the index just past the closing quote of the string
// literal that opens at `start`. An unterminated literal runs to the end.
fn pg_skip_string(query string, start int, backslash_escapes bool) int {
	mut i := start + 1
	for i < query.len {
		c := query[i]
		if backslash_escapes && c == `\\` {
			i += 2
			continue
		}
		if c == `'` {
			if i + 1 < query.len && query[i + 1] == `'` {
				i += 2
				continue
			}
			return i + 1
		}
		i++
	}
	return i
}

// pg_skip_quoted returns the index just past the closing delimiter of a quoted
// identifier. The delimiter is escaped by doubling it.
fn pg_skip_quoted(query string, start int, quote u8) int {
	mut i := start + 1
	for i < query.len {
		if query[i] == quote {
			if i + 1 < query.len && query[i + 1] == quote {
				i += 2
				continue
			}
			return i + 1
		}
		i++
	}
	return i
}

fn pg_skip_line_comment(query string, start int) int {
	mut i := start + 2
	for i < query.len && query[i] != `\n` {
		i++
	}
	return i
}

// pg_skip_block_comment skips a block comment. PostgreSQL block comments nest.
fn pg_skip_block_comment(query string, start int) int {
	mut depth := 0
	mut i := start
	for i < query.len {
		if i + 1 < query.len && query[i] == `/` && query[i + 1] == `*` {
			depth++
			i += 2
			continue
		}
		if i + 1 < query.len && query[i] == `*` && query[i + 1] == `/` {
			depth--
			i += 2
			if depth == 0 {
				return i
			}
			continue
		}
		i++
	}
	return i
}

// pg_scan_dollar handles what can follow a `$`: a `$n` parameter, or the
// opening `$tag$` of a dollar-quoted string, which is skipped as a whole.
// It returns the next index to scan and the parameter number it found (0 when
// the dollar did not start a parameter).
fn pg_scan_dollar(query string, start int) (int, int) {
	mut i := start + 1
	if i >= query.len {
		return i, 0
	}
	if query[i] >= `0` && query[i] <= `9` {
		mut num := 0
		for i < query.len && query[i] >= `0` && query[i] <= `9` {
			num = num * 10 + int(query[i] - `0`)
			i++
		}
		return i, num
	}
	mut tag_end := i
	for tag_end < query.len && pg_is_dollar_tag_char(query[tag_end]) {
		tag_end++
	}
	if tag_end >= query.len || query[tag_end] != `$` {
		// A lone `$` (or `$abc` without a closing `$`): not a dollar quote.
		return start + 1, 0
	}
	tag := query[start..tag_end + 1] // includes both `$`
	mut j := tag_end + 1
	for j + tag.len <= query.len {
		if query[j..j + tag.len] == tag {
			return j + tag.len, 0
		}
		j++
	}
	return query.len, 0
}
