import encoding.utf8

// The case tables special-case individual code points and ranges. Converting a
// rune that is already in its final case must leave it unchanged, for every
// code point in and around those ranges. 0..0x30000 holds every mapped code
// point below the fullwidth block, which is checked separately.
fn test_case_conversion_is_idempotent() {
	for cp in 0 .. 0x30000 {
		r := rune(cp).str()
		lower := utf8.to_lower(r)
		assert utf8.to_lower(lower) == lower, 'lower at ${cp:x}'
		upper := utf8.to_upper(r)
		assert utf8.to_upper(upper) == upper, 'upper at ${cp:x}'
	}
	for cp in 0xff00 .. 0x10000 {
		r := rune(cp).str()
		lower := utf8.to_lower(r)
		assert utf8.to_lower(lower) == lower, 'lower at ${cp:x}'
		upper := utf8.to_upper(r)
		assert utf8.to_upper(upper) == upper, 'upper at ${cp:x}'
	}
}

fn test_case_conversion_examples() {
	assert utf8.to_lower('HELLO ĂÔ') == 'hello ăô'
	assert utf8.to_upper('hello ăô') == 'HELLO ĂÔ'
	assert utf8.to_lower('ΑΒΓ') == 'αβγ'
	assert utf8.to_upper('αβγ') == 'ΑΒΓ'
	assert utf8.to_lower('АБВ') == 'абв'
	assert utf8.to_upper('абв') == 'АБВ'
	assert utf8.to_upper('ａｂｃ') == 'ＡＢＣ'
	assert utf8.to_lower('ＡＢＣ') == 'ａｂｃ'
	assert utf8.to_upper('ⓐⓑ') == 'ⒶⒷ'
	assert utf8.to_lower('ⒶⒷ') == 'ⓐⓑ'
	assert utf8.to_lower('Ĺ') == 'ĺ'
	assert utf8.to_upper('ĺ') == 'Ĺ'
	// Individual entries of the special-case tables.
	assert utf8.to_lower('Ÿ') == 'ÿ'
	assert utf8.to_upper('ÿ') == 'Ÿ'
	assert utf8.to_lower('Ǆ') == 'ǆ'
	assert utf8.to_upper('ǆ') == 'Ǆ'
	// 4-byte runes are copied unchanged by the case conversion.
	assert utf8.to_upper('🚀') == '🚀'
	assert utf8.to_lower('🚀') == '🚀'
	// Empty input has no rune to convert.
	assert utf8.to_upper('') == ''
	assert utf8.to_lower('') == ''
}
