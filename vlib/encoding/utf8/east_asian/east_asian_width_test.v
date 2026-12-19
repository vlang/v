module east_asian

fn test_width() {
	assert east_asian_width_property_at('A', 0) == .narrow
	assert east_asian_width_property_at('Ａ', 0) == .full
	assert east_asian_width_property_at('ｱ', 0) == .half
	assert east_asian_width_property_at('ア', 0) == .wide
	assert east_asian_width_property_at('☆', 0) == .ambiguous
	assert east_asian_width_property_at('ج', 0) == .neutral
	assert display_width('abc', 1) == 3
	assert display_width('ひらがな', 1) == 8
	assert display_width('カタカナ', 1) == 8
	assert display_width('ｶﾀｶﾅ', 1) == 4
	assert display_width('한글', 1) == 4
	assert display_width('한자', 1) == 4
	assert display_width('漢字', 1) == 4
	assert display_width('简体字', 1) == 6
	assert display_width('繁體字', 1) == 6
	assert display_width('अरबी लिपि', 1) == 9
	assert display_width('☆', 1) == 1
	assert display_width('☆', 2) == 2
	assert display_width('🐈👽📛', 1) == 6
}

fn test_width_at_entry_boundaries() {
	// A code point where an entry starts belongs to that entry, not to the
	// previous one, whose range ends one code point earlier.
	assert east_asian_width_property_at(' ', 0) == .narrow // 0x20 starts narrow
	assert east_asian_width_property_at('\x7f', 0) == .neutral // 0x7f starts neutral
	assert east_asian_width_property_at('\u00a1', 0) == .ambiguous // 0xa1 starts ambiguous
	assert east_asian_width_property_at('\u00a2', 0) == .narrow // 0xa2 starts narrow
}

fn test_width_table_uses_unsigned_unicode_bounds() {
	assert typeof(east_asian_width_data[0].point).name == 'u32'
	assert typeof(east_asian_width_data[0].len).name == 'u32'
	for entry in east_asian_width_data {
		assert entry.point <= 0x10ffff
		assert entry.len <= 0x110000 - entry.point
	}
}
