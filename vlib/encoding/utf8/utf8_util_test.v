import encoding.utf8

fn test_utf8_util() {
	// string test
	src := 'ăĂ ôÔ testo æ€”' //_\u1E5A\u1E5B<=>\u1F49\u1F41<=>\u0128\u012a\u012c" // len 29 runes, raw 49 bytes
	src_upper := 'ĂĂ ÔÔ TESTO Æ€”' //_\u1E5A\u1E5A<=>\u1F49\u1F49<=>\u0128\u012A\u012C"
	src_lower := 'ăă ôô testo æ€”' //_\u1E5B\u1E5B<=>\u1F41\u1F41<=>\u0129\u012B\u012D"
	upper := utf8.to_upper(src)
	lower := utf8.to_lower(src)
	assert upper == src_upper
	assert lower == src_lower

	assert utf8.to_upper('абвёabc12｛') == 'АБВЁABC12｛'
	assert utf8.to_lower('АБВЁABC12｛') == 'абвёabc12｛'

	// test len function
	assert utf8.len('') == 0
	assert utf8.len('pippo') == 5
	assert utf8.len(src) == 15 // 29
	assert src.len == 24 // 49

	// western punctuation
	a := '.abc?abcòàè.'
	assert utf8.is_punct(a, 0) == true
	assert utf8.is_punct('b', 0) == false
	assert utf8.is_rune_punct(0x002E) == true
	assert utf8.is_punct(a, 4) == true // ?
	assert utf8.is_punct(a, 14) == true // last .
	assert utf8.is_punct(a, 12) == false // è
	println('OK western')

	// global punctuation
	b := '.ĂĂa. ÔÔ TESTO Æ€'
	assert utf8.is_global_punct(b, 0) == true
	assert utf8.is_global_punct('.', 0) == true
	assert utf8.is_rune_punct(0x002E) == true
	assert utf8.is_global_punct(b, 6) == true // .
	assert utf8.is_global_punct(b, 1) == false // a

	// test utility functions
	assert utf8.get_rune(b, 0) == 0x002E
	c := 'a©★🚀'
	assert utf8.get_rune(c, 0) == `a` // 1 byte
	assert utf8.get_rune(c, 1) == `©` // 2 bytes
	assert utf8.get_rune(c, 3) == `★` // 3 bytes
	assert utf8.get_rune(c, 6) == `🚀` // 4 bytes
}

fn test_get_rune_invalid_utf8() {
	replacement := rune(0xfffd)
	invalid := '\xc1\xa1-\xed\xa0\x80-\xc3'
	assert utf8.get_rune(invalid, 0) == replacement
	assert utf8.get_rune(invalid, 1) == replacement
	assert utf8.get_rune(invalid, 2) == `-`
	assert utf8.get_rune(invalid, 3) == replacement
	assert utf8.get_rune(invalid, 4) == replacement
	assert utf8.get_rune(invalid, 5) == replacement
	assert utf8.get_rune(invalid, 6) == `-`
	assert utf8.get_rune(invalid, 7) == replacement
}

fn test_get_rune_out_of_range_is_not_nul() {
	replacement := rune(0xfffd)
	assert utf8.get_rune('', 0) == replacement
	assert utf8.get_rune('', 1) == replacement
	assert utf8.get_rune('a', -1) == replacement
	assert utf8.get_rune('a', 1) == replacement // index == len
	assert utf8.get_rune('a', 999) == replacement
	assert utf8.get_rune('a★', 4) == replacement // index == len
	// a NUL that is in the string is still a NUL
	assert utf8.get_rune('\x00', 0) == rune(0)
	assert utf8.get_rune('a\x00b', 1) == rune(0)
	assert utf8.get_rune('\x00', 1) == replacement
	// the predicates that take an index see no punctuation outside of the string
	assert utf8.is_punct('', 0) == false
	assert utf8.is_punct('.', 1) == false
	assert utf8.is_global_punct('', 0) == false
	assert utf8.is_global_punct('.', 1) == false
}

fn check_decode_rune_at(s string, index int, expected_rune rune, expected_size int) {
	r, size := utf8.decode_rune_at(s, index)
	assert r == expected_rune, 'rune at index ${index} of ${s.bytes().hex()}'
	assert size == expected_size, 'size at index ${index} of ${s.bytes().hex()}'
	assert utf8.get_rune(s, index) == r
}

fn test_decode_rune_at() {
	replacement := rune(0xfffd)
	// valid sequences return the rune and its length in bytes
	c := 'a©★🚀'
	check_decode_rune_at(c, 0, `a`, 1)
	check_decode_rune_at(c, 1, `©`, 2)
	check_decode_rune_at(c, 3, `★`, 3)
	check_decode_rune_at(c, 6, `🚀`, 4)
	check_decode_rune_at('\x00', 0, rune(0), 1)
	// outside of the string: the replacement rune with a size of 0
	check_decode_rune_at('', 0, replacement, 0)
	check_decode_rune_at('', -1, replacement, 0)
	check_decode_rune_at('a', -1, replacement, 0)
	check_decode_rune_at('a', 1, replacement, 0)
	check_decode_rune_at('a', 999, replacement, 0)
	check_decode_rune_at(c, c.len, replacement, 0)
	check_decode_rune_at('\x00', 1, replacement, 0)
	// invalid sequences: the replacement rune with a size of 1
	check_decode_rune_at(c, 2, replacement, 1) // second byte of ©
	check_decode_rune_at(c, 4, replacement, 1) // second byte of ★
	check_decode_rune_at(c, 9, replacement, 1) // last byte of 🚀
	check_decode_rune_at('\xff', 0, replacement, 1)
	check_decode_rune_at('\xf5a', 0, replacement, 1)
	check_decode_rune_at('\xe2\x98', 0, replacement, 1) // truncated ★
	check_decode_rune_at('\xc1\xa1', 0, replacement, 1) // overlong
	check_decode_rune_at('\xed\xa0\x80', 0, replacement, 1) // surrogate
	// a replacement rune that is really in the string has its own size of 3
	check_decode_rune_at('�', 0, replacement, 3)
	check_decode_rune_at('a�', 1, replacement, 3)
}

fn test_decode_rune_at_walks_a_string() {
	s := 'a©\xff★\x00🚀'
	mut runes := []rune{cap: 6}
	mut sizes := []int{cap: 6}
	mut i := 0
	for {
		r, size := utf8.decode_rune_at(s, i)
		if size == 0 {
			break
		}
		runes << r
		sizes << size
		i += size
	}
	assert i == s.len
	assert runes == [`a`, `©`, rune(0xfffd), `★`, rune(0), `🚀`]
	assert sizes == [1, 2, 1, 3, 1, 4]
	assert runes.len == utf8.len(s)
}

fn test_invalid_utf8_indexing_advances_one_byte() {
	replacement := '\uFFFD'
	invalid := '\xf5a'
	upper := '\xf5A'
	assert utf8.get_rune(invalid, 0) == rune(0xfffd)
	assert utf8.get_rune(invalid, 1) == `a`
	assert utf8.len(invalid) == 2
	assert utf8.raw_index(invalid, 0) == replacement
	assert utf8.raw_index(invalid, 1) == 'a'
	assert utf8.reverse(invalid) == 'a\uFFFD'
	assert utf8.to_upper(invalid) == upper
	assert utf8.to_lower(upper) == invalid
}

fn test_raw_indexing() {
	a := '我是V Lang!'

	// test non ascii characters
	assert utf8.raw_index(a, 0) == '我'
	assert utf8.raw_index(a, 1) == '是'

	// test ascii characters
	assert utf8.raw_index(a, 2) == 'V'
	assert utf8.raw_index(a, 3) == ' '
	assert utf8.raw_index(a, 4) == 'L'
	assert utf8.raw_index(a, 5) == 'a'
	assert utf8.raw_index(a, 6) == 'n'
	assert utf8.raw_index(a, 7) == 'g'
	assert utf8.raw_index(a, 8) == '!'

	// test differnt utf8 byte lengths
	c := 'a©★🚀'
	assert utf8.raw_index(c, 0) == 'a' // 1 byte
	assert utf8.raw_index(c, 1) == '©' // 2 bytes
	assert utf8.raw_index(c, 2) == '★' // 3 bytes
	assert utf8.raw_index(c, 3) == '🚀' // 4 bytes
}

fn test_reversed() {
	a := '我是V Lang!'
	b := '你好世界hello world'
	assert utf8.reverse(a) == '!gnaL V是我'
	assert utf8.reverse(b) == 'dlrow olleh界世好你'
}

fn test_reverse_of_one_rune_matches_longer_strings() {
	replacement := rune(0xfffd).str()
	assert utf8.reverse('') == ''
	// Every one byte string is one rune: ASCII (NUL included) is kept, while a lone
	// continuation byte, an invalid lead byte and a truncated lead byte are replaced.
	for b in 0 .. 0x100 {
		bytes := [u8(b), 0]!
		// Borrow the NUL-terminated storage for this iteration's one-byte string.
		one := unsafe { tos(&bytes[0], 1) }
		expected := if b < 0x80 { one } else { replacement }
		assert utf8.len(one) == 1
		assert utf8.reverse(one) == expected, 'byte 0x${b:02x}'
		assert utf8.reverse('x' + one + 'y') == 'y' + expected + 'x', 'byte 0x${b:02x}'
	}
	// One valid rune of 2, 3 and 4 bytes is returned unchanged.
	for valid in ['©', '★', '🚀']! {
		assert utf8.len(valid) == 1
		assert utf8.reverse(valid) == valid
		assert utf8.reverse('x' + valid + 'y') == 'y' + valid + 'x'
	}
	// Longer invalid sequences give one replacement rune per byte.
	invalid_sequences := [
		[u8(0xe4), 0xbd], // truncated 3 byte sequence
		[u8(0xf0), 0x9f, 0x9a], // truncated 4 byte sequence
		[u8(0xc0), 0x80], // overlong 2 byte encoding
		[u8(0xe0), 0x80, 0x80], // overlong 3 byte encoding
		[u8(0xf0), 0x80, 0x80, 0x80], // overlong 4 byte encoding
		[u8(0xed), 0xa0, 0x80], // surrogate U+D800
		[u8(0xf4), 0x90, 0x80, 0x80], // above U+10FFFF
	]
	for bytes in invalid_sequences {
		invalid := bytes.bytestr()
		expected := replacement.repeat(bytes.len)
		assert utf8.len(invalid) == bytes.len
		assert utf8.reverse(invalid) == expected, bytes.hex()
		assert utf8.reverse('x' + invalid + 'y') == 'y' + expected + 'x', bytes.hex()
	}
}

fn test_is_control() {
	for ra in `a` .. `z` {
		assert utf8.is_control(ra) == false
	}

	for ra in `A` .. `Z` {
		assert utf8.is_control(ra) == false
	}

	assert utf8.is_control(rune(0x01)) == true
	assert utf8.is_control(rune(0x0100)) == false
}

fn test_is_letter() {
	for ra in `a` .. `z` {
		assert utf8.is_letter(ra) == true
	}

	for ra in `A` .. `Z` {
		assert utf8.is_letter(ra) == true
	}

	assert utf8.is_letter(`ɀ`) == true
	assert utf8.is_letter(`ȶ`) == true
	assert utf8.is_letter(`ȹ`) == true
}

fn test_is_space() {
	for ra in `a` .. `z` {
		assert utf8.is_space(ra) == false
	}

	for ra in `A` .. `Z` {
		assert utf8.is_space(ra) == false
	}

	assert utf8.is_space(`\u202f`) == true
	assert utf8.is_space(`\u2009`) == true
	assert utf8.is_space(`\u00A0`) == true
}

fn test_is_number() {
	for ra in `a` .. `z` {
		assert utf8.is_number(ra) == false
	}

	for ra in `A` .. `Z` {
		assert utf8.is_number(ra) == false
	}

	for ra in `0` .. `1` {
		assert utf8.is_number(ra) == true
	}

	assert utf8.is_number(`\u2164`) == true
	assert utf8.is_number(`\u2188`) == true
	assert utf8.is_number(`\u3029`) == true
}

fn test_validate_str_accepts_well_formed_utf8() {
	assert utf8.validate_str('')
	assert utf8.validate_str('plain ascii')
	assert utf8.validate_str('ascii + accents: ăâ êñ 中文 日本語 😀')
	assert utf8.validate_str('mixed 漢字 and latin')
}

fn test_validate_str_rejects_broken_utf8() {
	// truncated continuation byte
	assert !utf8.validate_str('\xc3')
	// lone continuation byte
	assert !utf8.validate_str('\x80')
	// overlong 2-byte encoding of '/'
	assert !utf8.validate_str('\xc0\xaf')
	// 4-byte sequence with a first byte that promises fewer
	assert !utf8.validate_str('\xf0\x9f')
	// continuation after a complete sequence
	assert !utf8.validate_str('a\x80')
}

const validation_inputs = ['ok', '中文', 'ăâ êñ', 'broken \xff byte', 'truncated \xe2\x82']!

fn test_validate_agrees_with_validate_str() {
	// validate reads raw bytes, validate_str reads a string; both must agree
	assert utf8.validate(unsafe { nil }, 0) == utf8.validate_str('')
	for s in validation_inputs {
		assert utf8.validate(unsafe { s.str }, s.len) == utf8.validate_str(s)
	}
	// an explicit length shorter than the buffer must be judged on that prefix alone
	s := 'ok\xffxy'
	assert !utf8.validate(unsafe { s.str }, s.len)
	assert utf8.validate(unsafe { s.str }, 2)
	assert utf8.validate_str('ok')
}

const punctuation_comparison_runes = [rune(`!`), `.`, `,`, `;`, `'`, `/`, `*`, `¿`, `।`, `⸘`]!

// NOTE: is_rune_punct and is_rune_global_punct currently share one table and one
// implementation body, so they agree on every input. This is the observed behaviour.
fn test_is_rune_global_punct_matches_is_rune_punct() {
	for r in punctuation_comparison_runes {
		assert utf8.is_rune_global_punct(r) == utf8.is_rune_punct(r)
	}
}

const global_punctuation_runes = [rune(`!`), `?`, `#`, `%`, `(`, `)`, `-`, `[`, `]`, `{`, `}`,
	`¿`, `¡`]!

fn test_is_rune_global_punct_identifies_global_punctuation() {
	for r in global_punctuation_runes {
		assert utf8.is_rune_global_punct(r)
	}
}

const non_punctuation_runes = [rune(`a`), `Z`, `5`, `\n`, ` `, `\t`]!

fn test_is_rune_global_punct_rejects_letters_and_digits() {
	for r in non_punctuation_runes {
		assert !utf8.is_rune_global_punct(r)
	}
}

const punctuation_inputs = ['!x', '.x', 'あ!', 'x!', '']!

// is_global_punct is is_rune_global_punct applied at a byte index
fn test_is_global_punct_agrees_with_the_rune_form() {
	for s in punctuation_inputs {
		for i in 0 .. s.len {
			r := utf8.get_rune(s, i)
			if r != rune(-1) {
				assert utf8.is_global_punct(s, i) == utf8.is_rune_global_punct(r)
			}
		}
	}
}

fn test_is_punct_true() {
	assert utf8.is_punct('!', 0)
	assert utf8.is_rune_punct(`!`)
	assert utf8.is_punct('.', 0)
	assert utf8.is_rune_punct(`.`)
	assert utf8.is_punct(',', 0)
	assert utf8.is_rune_punct(`,`)
	assert utf8.is_punct(';', 0)
	assert utf8.is_rune_punct(`;`)
	assert utf8.is_punct("'", 0)
	assert utf8.is_rune_punct(`'`)
	assert utf8.is_punct(',', 0)
	assert utf8.is_rune_punct(`,`)
	assert utf8.is_punct('/', 0)
	assert utf8.is_rune_punct(`/`)
	assert utf8.is_punct('*', 0)
	assert utf8.is_rune_punct(`*`)
}

fn test_is_punct_false() {
	assert !utf8.is_punct('a', 0)
	assert !utf8.is_rune_punct(`a`)
	assert !utf8.is_punct('ç', 0)
	assert !utf8.is_rune_punct(`ç`)
	assert !utf8.is_punct('á', 0)
	assert !utf8.is_rune_punct(`á`)
	// '-' is U+002D HYPHEN-MINUS, category Pd, so it is punctuation.
	// The old western-only table omitted it and this asserted otherwise.
	assert utf8.is_punct('-', 0)
	assert utf8.is_rune_punct(`-`)
}

// Parity with Go's unicode package over every code point, 0 to 0x10FFFF.
//
// The checksums are Go 1.26.1's own answers. A per-code-point golden file would
// be 1,114,112 lines, so instead each predicate is checksummed: any difference
// anywhere in the range changes the checksum. The counts are asserted too, so a
// mismatch also says how many code points are involved.
//
// When one of these fails, the failing predicate is the one named in the
// message; locate the differing code points by bisecting the range.

const fnv_offset = u64(0xcbf29ce484222325)
const fnv_prime = u64(0x100000001b3)

const go_is_letter_hash = u64(13616155193125678021)
const go_is_number_hash = u64(3955269138510666186)
const go_is_rune_punct_hash = u64(4940863109027226707)
const go_is_space_hash = u64(420366091043129260)
const go_is_control_hash = u64(15556758279732414322)
const go_not_letter_hash = u64(646384382061300257)
const go_not_space_hash = u64(3036783156973015008)
const go_not_punct_hash = u64(13612170359890156487)

const go_letter_count = 136104
const go_number_count = 1831
const go_punct_count = 842
const go_space_count = 25
const go_control_count = 65

struct ParityFnv {
mut:
	h u64
}

fn (mut f ParityFnv) b(v u8) {
	f.h ^= u64(v)
	f.h *= fnv_prime
}

fn parity_bit(v bool) u8 {
	return if v { 1 } else { 0 }
}

fn test_is_letter_matches_go() {
	mut f := ParityFnv{}
	f.h = fnv_offset
	mut fn_ := ParityFnv{}
	fn_.h = fnv_offset
	mut count := 0
	for i in 0 .. 0x10FFFF + 1 {
		r := rune(i)
		yes := utf8.is_letter(r)
		f.b(parity_bit(yes))
		fn_.b(parity_bit(!yes))
		if yes {
			count++
		}
	}
	assert count == go_letter_count, 'is_letter count ${count} != ${go_letter_count}'
	assert f.h == go_is_letter_hash, 'is_letter checksum ${f.h} != ${go_is_letter_hash}'
	assert fn_.h == go_not_letter_hash, 'is_letter negative checksum mismatch'
}

fn test_is_number_matches_go() {
	mut f := ParityFnv{}
	f.h = fnv_offset
	mut count := 0
	for i in 0 .. 0x10FFFF + 1 {
		yes := utf8.is_number(rune(i))
		f.b(parity_bit(yes))
		if yes {
			count++
		}
	}
	assert count == go_number_count, 'is_number count ${count} != ${go_number_count}'
	assert f.h == go_is_number_hash, 'is_number checksum ${f.h} != ${go_is_number_hash}'
}

fn test_is_rune_punct_matches_go() {
	mut f := ParityFnv{}
	f.h = fnv_offset
	mut fn_ := ParityFnv{}
	fn_.h = fnv_offset
	mut count := 0
	for i in 0 .. 0x10FFFF + 1 {
		r := rune(i)
		yes := utf8.is_rune_punct(r)
		f.b(parity_bit(yes))
		fn_.b(parity_bit(!yes))
		if yes {
			count++
		}
	}
	assert count == go_punct_count, 'is_rune_punct count ${count} != ${go_punct_count}'
	assert f.h == go_is_rune_punct_hash, 'is_rune_punct checksum ${f.h} != ${go_is_rune_punct_hash}'
	assert fn_.h == go_not_punct_hash, 'is_rune_punct negative checksum mismatch'
}

fn test_is_space_matches_go() {
	mut f := ParityFnv{}
	f.h = fnv_offset
	mut fn_ := ParityFnv{}
	fn_.h = fnv_offset
	mut count := 0
	for i in 0 .. 0x10FFFF + 1 {
		r := rune(i)
		yes := utf8.is_space(r)
		f.b(parity_bit(yes))
		fn_.b(parity_bit(!yes))
		if yes {
			count++
		}
	}
	assert count == go_space_count, 'is_space count ${count} != ${go_space_count}'
	assert f.h == go_is_space_hash, 'is_space checksum ${f.h} != ${go_is_space_hash}'
	assert fn_.h == go_not_space_hash, 'is_space negative checksum mismatch'
}

fn test_is_control_matches_go() {
	mut f := ParityFnv{}
	f.h = fnv_offset
	mut count := 0
	for i in 0 .. 0x10FFFF + 1 {
		yes := utf8.is_control(rune(i))
		f.b(parity_bit(yes))
		if yes {
			count++
		}
	}
	assert count == go_control_count, 'is_control count ${count} != ${go_control_count}'
	assert f.h == go_is_control_hash, 'is_control checksum ${f.h} != ${go_is_control_hash}'
}

fn test_fullwidth_latin_to_upper() {
	assert utf8.to_upper('ａｂｃｘｙｚ') == 'ＡＢＣＸＹＺ'
	assert utf8.to_upper('Ｖ ｌａｎｇ') == 'Ｖ ＬＡＮＧ'
}

fn test_fullwidth_latin_to_lower() {
	assert utf8.to_lower('ＡＢＣＸＹＺ') == 'ａｂｃｘｙｚ'
	assert utf8.to_lower('Ｖ ＬＡＮＧ') == 'ｖ ｌａｎｇ'
}

fn test_fullwidth_latin_round_trip() {
	upper := 'ＡＢＣＤＥＦＧＨＩＪＫＬＭＮＯＰＱＲＳＴＵＶＷＸＹＺ'
	lower := 'ａｂｃｄｅｆｇｈｉｊｋｌｍｎｏｐｑｒｓｔｕｖｗｘｙｚ'
	assert utf8.to_upper(lower) == upper
	assert utf8.to_lower(upper) == lower
	assert utf8.to_upper(upper) == upper
	assert utf8.to_lower(lower) == lower
}

fn test_cyrillic_letters_with_hook_or_tail_keep_their_letter() {
	// U+04C1..U+04CE pair an odd capital with the next even small letter,
	// unlike the rest of U+048A..U+04FF; U+04C0 and U+04CF are a pair.
	upper := 'ӁӃӅӇӉӋӍӀ'
	lower := 'ӂӄӆӈӊӌӎӏ'
	assert utf8.to_upper(lower) == upper
	assert utf8.to_lower(upper) == lower
	assert utf8.to_upper(upper) == upper
	assert utf8.to_lower(lower) == lower
	assert utf8.to_upper(lower) == lower.to_upper()
	assert utf8.to_lower(upper) == upper.to_lower()
}

fn test_georgian_case_mapping() {
	mkhedruli := 'ქართული'
	mtavruli := 'ᲥᲐᲠᲗᲣᲚᲘ'
	assert utf8.to_upper(mkhedruli) == mtavruli
	assert utf8.to_lower(mtavruli) == mkhedruli
	asomtavruli := 'ႠႡႢჇჍ'
	nuskhuri := 'ⴀⴁⴂⴧⴭ'
	assert utf8.to_lower(asomtavruli) == nuskhuri
	assert utf8.to_upper(nuskhuri) == asomtavruli
	assert utf8.to_upper(mkhedruli) == mkhedruli.to_upper()
	assert utf8.to_lower(asomtavruli) == asomtavruli.to_lower()
}
