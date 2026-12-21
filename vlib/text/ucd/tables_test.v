module ucd

fn test_hex_value_parses_both_cases() {
	assert hex_value('0') == 0
	assert hex_value('9') == 9
	assert hex_value('a') == 10
	assert hex_value('F') == 15
	assert hex_value('10') == 16
	assert hex_value('a1B2') == 0xa1b2
}

fn test_hex_value_ignores_non_hex_characters() {
	// The decoder reads hex digits and skips everything else, so a prefixed
	// literal decodes to the same value as the bare digits.
	assert hex_value('0x1f') == 0x1f
	assert hex_value('zz') == 0
	assert hex_value('') == 0
}

fn test_dec_value_parses_digits() {
	assert dec_value('0') == 0
	assert dec_value('42') == 42
	assert dec_value('007') == 7
	assert dec_value('') == 0
	// Non-digits are skipped, the way hex_value skips them.
	assert dec_value('1 2') == 12
}

fn test_parse_ranges_decodes_records() {
	assert parse_ranges('').len == 0
	assert parse_ranges(' \n\t').len == 0
	ranges := parse_ranges('0041 005a 1\n0061 007a 2\n')
	assert ranges.len == 2
	assert ranges[0].lo == 0x41
	assert ranges[0].hi == 0x5a
	assert ranges[0].value == 1
	assert ranges[1].lo == 0x61
	assert ranges[1].hi == 0x7a
	assert ranges[1].value == 2
}

fn test_parse_ranges_accepts_mixed_whitespace_and_a_missing_final_newline() {
	ranges := parse_ranges('0000\t0009  3\r\n000a 000a 2')
	assert ranges.len == 2
	assert ranges[0].lo == 0
	assert ranges[0].hi == 9
	assert ranges[0].value == 3
	assert ranges[1].lo == 10
	assert ranges[1].hi == 10
	assert ranges[1].value == 2
}

fn test_parse_names_keeps_interior_empty_values() {
	assert parse_names('').len == 0
	names := parse_names('L\nR\nAL\n')
	assert names.len == 3
	assert names[0] == 'L'
	assert names[2] == 'AL'
	// The trailing empty line is the data ending, but an empty line in the
	// middle is a value: the joining groups intern '' for "no group".
	inner := parse_names('A\n\nB\n')
	assert inner.len == 3
	assert inner[1] == ''
}

fn test_parse_names_trims_each_value() {
	names := parse_names(' A \r\nB')
	assert names.len == 2
	assert names[0] == 'A'
	assert names[1] == 'B'
}

fn test_parse_ints_decodes_non_negative_decimals() {
	assert parse_ints('').len == 0
	assert parse_ints('1 2 3') == [1, 2, 3]
	assert parse_ints('10\n20\t30') == [10, 20, 30]
	assert parse_ints('0 00 007') == [0, 0, 7]
	// A malformed word ends the value rather than failing the parse.
	assert parse_ints('1x2') == [1, 2]
}

fn test_codepoint_name_delta_tables() {
	cps := codepoint_name_cps()
	offsets := codepoint_name_offsets()
	prefix := codepoint_name_prefix()
	assert cps.len > 0
	// One offset more than there are names, so the last suffix has an end.
	assert offsets.len == cps.len + 1
	assert prefix.len == cps.len
	// The codepoints are delta coded and sorted, so every step is positive.
	mut cp := cps[0]
	for i in 1 .. cps.len {
		next := cp + cps[i]
		assert next > cp
		cp = next
	}
}

fn test_lookup_range_finds_the_covering_range() {
	ranges := [
		CodeRange{
			lo:    0x10
			hi:    0x1f
			value: 1
		},
		CodeRange{
			lo:    0x30
			hi:    0x39
			value: 2
		},
	]
	empty := []CodeRange{}
	assert lookup_range(empty, 0x41, 99) == 99
	// Before the first range.
	assert lookup_range(ranges, 0x0f, 99) == 99
	// Both ends of a range are inside it.
	assert lookup_range(ranges, 0x10, 99) == 1
	assert lookup_range(ranges, 0x1f, 99) == 1
	// A gap between two ranges.
	assert lookup_range(ranges, 0x20, 99) == 99
	assert lookup_range(ranges, 0x30, 99) == 2
	assert lookup_range(ranges, 0x39, 99) == 2
	// After the last range.
	assert lookup_range(ranges, 0x40, 99) == 99
}
