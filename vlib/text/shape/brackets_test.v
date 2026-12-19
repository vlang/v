module shape

// bracket_found asks whether the table has an entry for cp, which is the
// option as a plain question.
fn bracket_found(b []BracketPair, cp u32) bool {
	_ := b.find(cp) or { return false }
	return true
}

fn test_parse_bracket_table() {
	data := '0028 0029 o\n0029 0028 c\n2329 232A o 3008\n232A 2329 c 3009\n'
	entries := parse_bracket_table(data)
	assert entries.len == 4
	assert entries[0].cp == u32(0x28)
	assert entries[0].paired == u32(0x29)
	assert entries[0].kind == bracket_open
	assert entries[0].canonical == u32(0)
	assert entries[1].kind == bracket_close
	// The fourth field is the canonical equivalent, recorded only when present.
	assert entries[2].cp == u32(0x2329)
	assert entries[2].canonical == u32(0x3008)
	assert entries[3].canonical == u32(0x3009)
}

fn test_parse_bracket_table_skips_malformed() {
	// Blank lines and short records are skipped rather than parsed as zero.
	entries := parse_bracket_table('\n  \n0028\n0028 0029 o\n')
	assert entries.len == 1
	assert entries[0].cp == u32(0x28)
	assert parse_bracket_table('').len == 0
}

fn test_bracket_table_is_sorted_and_finds_known_pairs() {
	b := bracket_table()
	assert b.len > 0
	open := b.find(u32(0x28)) or {
		assert false, 'no entry for ('
		return
	}
	assert open.paired == u32(0x29)
	assert open.kind == bracket_open
	close := b.find(u32(0x29)) or {
		assert false, 'no entry for )'
		return
	}
	assert close.kind == bracket_close
	// A letter is not a bracket.
	assert !bracket_found(b, u32(0x41))
}

fn test_find_bracket_misses() {
	b := bracket_table()
	// Search below the first codepoint and past the last one both miss.
	assert !bracket_found(b, u32(0))
	assert !bracket_found(b, u32(0x10FFFF))
}

fn test_canonical_form() {
	b := bracket_table()
	// U+2329 canonically decomposes to U+3008 and U+232A to U+3009.
	assert b.canonical_form(u32(0x2329)) == u32(0x3008)
	assert b.canonical_form(u32(0x232A)) == u32(0x3009)
	// The composed forms have no decomposition of their own.
	assert b.canonical_form(u32(0x3008)) == u32(0x3008)
	assert b.canonical_form(u32(0x3009)) == u32(0x3009)
	// A codepoint with no bracket entry is its own canonical form.
	assert b.canonical_form(u32(0x41)) == u32(0x41)
}

fn test_same_bracket() {
	b := bracket_table()
	open_paren := b.find(u32(0x28)) or {
		assert false, 'no entry for ('
		return
	}
	assert b.same_bracket(open_paren, u32(0x29))
	assert !b.same_bracket(open_paren, u32(0x5D))
	// BD16 compares canonical equivalents: the angle bracket pairs match
	// across the U+2329/U+3008 distinction.
	open_angle := b.find(u32(0x2329)) or {
		assert false, 'no entry for U+2329'
		return
	}
	assert b.same_bracket(open_angle, u32(0x232A))
	assert b.same_bracket(open_angle, u32(0x3009))
}
