module term

fn test_printable_len_graphemes() {
	// plain ASCII
	assert printable_len('') == 0
	assert printable_len('abc') == 3

	// wide CJK
	assert printable_len('世界') == 4

	// combining mark
	assert printable_len('\u006E\u0303') == 1

	// ZWJ emoji sequences
	assert printable_len('\U0001F3F3\uFE0F\u200D\U0001F308') == 2 // flag + ZWJ + rainbow
	assert printable_len('👩🏽‍💻') == 2 // woman + skin tone + ZWJ + laptop

	// Thai with combining vowels / tone marks
	assert printable_len('ห์') == 1
	assert printable_len('ปีเตอร์') == 5
}

fn test_printable_len_ansi_sgr() {
	assert printable_len('\x1b[31mred\x1b[0m') == 3
	assert printable_len('\x1b[1;32mbold green\x1b[0m') == 10
	assert printable_len('a\x1b[0mb\x1b[0mc') == 3

	// only escapes
	assert printable_len('\x1b[31m') == 0
	assert printable_len('\x1b[0m\x1b[1m') == 0
}

fn test_printable_len_ansi_osc() {
	// OSC 8 hyperlink, BEL-terminated
	assert printable_len('\x1b]8;;https://example.com\x07link\x1b]8;;\x07') == 4

	// OSC 8 hyperlink, ST-terminated
	assert printable_len('\x1b]8;;https://example.com\x1b\\link\x1b]8;;\x1b\\') == 4
}

fn test_printable_len_ansi_other() {
	// two-byte escapes
	assert printable_len('\x1bMabc') == 3 // reverse index
	assert printable_len('\x1b7abc\x1b8') == 3 // save/restore cursor

	// CSI with non-SGR final byte
	assert printable_len('\x1b[2Jhello') == 5 // clear screen
	assert printable_len('\x1b[1;1Hxy') == 2 // cursor home

	// DCS
	assert printable_len('\x1bPq#0;2;0;0;0\x1b\\abc') == 3

	// APC / PM
	assert printable_len('\x1b_apc\x1b\\xy') == 2
	assert printable_len('\x1b^pm\x1b\\xy') == 2
}

fn test_printable_len_ansi_inside_cluster() {
	// escape between base char and combining mark
	assert printable_len('\u006E\x1b[31m\u0303\x1b[0m') == 1

	// escape between ZWJ components
	assert printable_len('\U0001F3F3\x1b[0m\uFE0F\u200D\U0001F308') == 2

	// escape before a wide char
	assert printable_len('\x1b[31m世\x1b[0m') == 2
}

fn test_printable_len_unterminated_ansi() {
	// unterminated sequences consume to end; no crash
	assert printable_len('abc\x1b[') == 3
	assert printable_len('abc\x1b]8;;url') == 3
	assert printable_len('\x1b') == 0
	assert printable_len('\x1b[') == 0
}

fn test_printable_len_ansi_intermediate_bytes() {
	assert printable_len('\x1b(Babc') == 3
	assert printable_len('\x1b#8abc') == 3
	assert printable_len('abc\x1b(') == 3
	assert printable_len('\x1b(') == 0
}

fn test_printable_len_uses_existing_string_width_rules() {
	for text in ['a\n', '\r\n', '\t', '🇦🇺'] {
		assert printable_len('\x1b[31m' + text + '\x1b[0m') == utf8_str_visible_length(text)
	}
}

fn test_utf8_len_counts_the_leading_zero_bits() {
	assert utf8_len(0x00) == 7
	assert utf8_len(0x01) == 7
	assert utf8_len(0x02) == 6
	assert utf8_len(0x04) == 5
	assert utf8_len(0x08) == 4
	assert utf8_len(0x10) == 3
	assert utf8_len(0x20) == 2
	assert utf8_len(0x40) == 1
	assert utf8_len(0x80) == 0
	assert utf8_len(0xC0) == 0
	assert utf8_len(0xFF) == 0
}

fn test_utf8_len_agrees_with_a_leading_zero_count_for_every_byte() {
	for b in 0 .. 256 {
		mut expected := 0
		for shift := 7; shift >= 0; shift-- {
			if (b & (1 << shift)) != 0 {
				break
			}
			expected++
		}
		// an all zero byte has eight leading zeros, but the count saturates
		if expected > 7 {
			expected = 7
		}
		assert utf8_len(u8(b)) == expected, 'byte ${b}'
	}
}

fn test_utf8_len_of_the_complemented_lead_byte_gives_the_sequence_length() {
	// utf8_getchar passes u8(~c), so the leading zero bits of the complement
	// are the leading one bits of the lead byte.
	assert utf8_len(u8(~0x00)) == 0
	assert utf8_len(u8(~0x7F)) == 0
	assert utf8_len(u8(~0x80)) == 1
	assert utf8_len(u8(~0xC0)) == 2
	assert utf8_len(u8(~0xDF)) == 2
	assert utf8_len(u8(~0xE0)) == 3
	assert utf8_len(u8(~0xEF)) == 3
	assert utf8_len(u8(~0xF0)) == 4
	assert utf8_len(u8(~0xF7)) == 4
	assert utf8_len(u8(~0xFF)) == 7
}

fn test_utf8_len_separates_every_class_of_lead_byte() {
	for b in 0 .. 256 {
		len := utf8_len(u8(~b))
		assert len <= 7, 'byte ${b}'
		if b < 0x80 {
			assert len == 0, 'plain byte ${b}'
		} else if b < 0xC0 {
			assert len == 1, 'continuation byte ${b}'
		} else if b < 0xE0 {
			assert len == 2, 'two byte lead ${b}'
		} else if b < 0xF0 {
			assert len == 3, 'three byte lead ${b}'
		} else {
			assert len >= 4, 'four byte lead ${b}'
		}
	}
}
