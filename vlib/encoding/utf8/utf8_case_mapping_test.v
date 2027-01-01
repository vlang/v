import encoding.utf8

// The case tables special-case individual code points and ranges. Converting a
// rune that is already in its final case must leave it unchanged, for every
// code point in and around those ranges. 0..0x30000 holds every mapped code
// point, including the fullwidth block at 0xff00..0x10000.
fn test_case_conversion_is_idempotent() {
	for cp in 0 .. 0x30000 {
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
	// 4-byte uncased runes are copied unchanged by the case conversion.
	assert utf8.to_upper('🚀') == '🚀'
	assert utf8.to_lower('🚀') == '🚀'
	// Empty input has no rune to convert.
	assert utf8.to_upper('') == ''
	assert utf8.to_lower('') == ''
}

fn test_case_conversion_matches_rune_simple_mappings() {
	for cp in 0 .. 0x30000 {
		if cp >= 0xd800 && cp <= 0xdfff {
			continue
		}
		r := rune(cp)
		s := r.str()
		lower := utf8.to_lower(s)
		upper := utf8.to_upper(s)
		assert lower == r.to_lower().str(), 'lower mismatch at U+${cp:04X}'
		assert upper == r.to_upper().str(), 'upper mismatch at U+${cp:04X}'
		assert utf8.validate_str(lower), 'invalid utf8 lower at U+${cp:04X}'
		assert utf8.validate_str(upper), 'invalid utf8 upper at U+${cp:04X}'
	}
}

fn test_case_conversion_missing_blocks_and_byte_length_changes() {
	// Previously missed Latin Extended-B letters.
	assert utf8.to_lower('ƏƆƁƊƐ') == 'əɔɓɗɛ'
	assert utf8.to_upper('əɔɓɗɛ') == 'ƏƆƁƊƐ'
	// Cyrillic Supplement (U+0500..U+052F) and Extended-B.
	assert utf8.to_upper('ԥ') == 'Ԥ'
	assert utf8.to_lower('Ԥ') == 'ԥ'
	assert utf8.to_upper('ꙁ') == 'Ꙁ'
	assert utf8.to_lower('Ꙁ') == 'ꙁ'
	// Greek final sigma maps to capital sigma; simple lowercase of sigma stays σ.
	assert utf8.to_upper('ςσ') == 'ΣΣ'
	assert utf8.to_lower('Σ') == 'σ'
	// Roman numerals (U+2160..U+217F).
	assert utf8.to_lower('Ⅷ') == 'ⅷ'
	assert utf8.to_upper('ⅷ') == 'Ⅷ'
	// Glagolitic, Coptic, Cherokee, and Latin Extended-D.
	assert utf8.to_lower('Ⰰ') == 'ⰰ'
	assert utf8.to_upper('ⰰ') == 'Ⰰ'
	assert utf8.to_lower('Ⲁ') == 'ⲁ'
	assert utf8.to_upper('ⲁ') == 'Ⲁ'
	assert utf8.to_lower('Ꭰ') == 'ꭰ'
	assert utf8.to_upper('ꭰ') == 'Ꭰ'
	assert utf8.to_lower('Ꜳ') == 'ꜳ'
	assert utf8.to_upper('ꜳ') == 'Ꜳ'
	// Simple mappings that shrink UTF-8 byte length (Turkish dotted/dotless I, long s, sharp s, letterlike).
	assert utf8.to_lower('İ') == 'i'
	assert utf8.to_upper('ı') == 'I'
	assert utf8.to_upper('ſ') == 'S'
	assert utf8.to_lower('ẞ') == 'ß'
	assert utf8.to_upper('ß') == 'ß'
	assert utf8.to_lower('KÅΩ') == 'kåω'
	assert utf8.to_upper('ᲀ') == 'В'
	// Simple mappings that expand UTF-8 byte length (2 bytes -> 3 bytes), including buffer growth.
	assert utf8.to_lower('ȺȾ') == 'ⱥⱦ'
	assert utf8.to_upper('ⱥⱦ') == 'ȺȾ'
	assert utf8.to_upper('ɥ') == 'Ɥ'
	assert utf8.to_lower('Ɥ') == 'ɥ'
	expanded_input := 'ɥ'.repeat(64) + 'a'
	expanded_expected := 'Ɥ'.repeat(64) + 'A'
	assert utf8.to_upper(expanded_input) == expanded_expected
	assert utf8.to_lower(expanded_expected) == expanded_input
	assert utf8.to_upper('ɥa') == 'ꞍA'
	// 4-byte cased scripts (Deseret, Osage, Vithkuqi, Old Hungarian, Warang Citi, Medefaidrin, Adlam).
	assert utf8.to_lower('𐐀𐒰𐕰𐲀𑢠𖹀𞤀') == '𐐨𐓘𐖗𐳀𑣀𖹠𞤢'
	assert utf8.to_upper('𐐨𐓘𐖗𐳀𑣀𖹠𞤢') == '𐐀𐒰𐕰𐲀𑢠𖹀𞤀'
}
