// The UTF-8 encoding of U+FFFD, the replacement character.
const replacement_bytes = [u8(0xef), 0xbf, 0xbd]

struct ValidCodePoint {
	code  u32
	bytes []u8 // the expected UTF-8 bytes
}

// Valid code points at both ends of every encoded length, and on both sides of the surrogate range.
const valid_code_points = [
	ValidCodePoint{
		code:  0x00
		bytes: [u8(0x00)]
	},
	ValidCodePoint{
		code:  0x41
		bytes: [u8(0x41)]
	},
	ValidCodePoint{
		code:  0x7f
		bytes: [u8(0x7f)]
	},
	ValidCodePoint{
		code:  0x80
		bytes: [u8(0xc2), 0x80]
	},
	ValidCodePoint{
		code:  0x7ff
		bytes: [u8(0xdf), 0xbf]
	},
	ValidCodePoint{
		code:  0x800
		bytes: [u8(0xe0), 0xa0, 0x80]
	},
	ValidCodePoint{
		code:  0xd7ff // the last code point before the surrogates
		bytes: [u8(0xed), 0x9f, 0xbf]
	},
	ValidCodePoint{
		code:  0xe000 // the first code point after the surrogates
		bytes: [u8(0xee), 0x80, 0x80]
	},
	ValidCodePoint{
		code:  0xfffd
		bytes: [u8(0xef), 0xbf, 0xbd]
	},
	ValidCodePoint{
		code:  0xffff
		bytes: [u8(0xef), 0xbf, 0xbf]
	},
	ValidCodePoint{
		code:  0x10000
		bytes: [u8(0xf0), 0x90, 0x80, 0x80]
	},
	ValidCodePoint{
		code:  0x10ffff // the last valid code point
		bytes: [u8(0xf4), 0x8f, 0xbf, 0xbf]
	},
]

// Surrogate halves and values above 0x10FFFF are not Unicode scalar values.
const invalid_code_points = [u32(0xd800), 0xdbff, 0xdc00, 0xdfff, 0x110000, 0x7fffffff, 0x80000000,
	0xffffffff]

fn encode(code u32) []u8 {
	mut buf := [5]u8{}
	n := unsafe { utf32_decode_to_buffer(code, mut &buf[0]) }
	return buf[..n].clone()
}

fn test_utf32_decode_to_buffer_keeps_valid_code_points() {
	for v in valid_code_points {
		assert encode(v.code) == v.bytes, 'code 0x${v.code:x}'
	}
}

fn test_utf32_decode_to_buffer_writes_the_replacement_character_for_an_invalid_code_point() {
	for code in invalid_code_points {
		assert encode(code) == replacement_bytes, 'code 0x${code:x}'
	}
}

fn test_utf32_to_str_no_malloc_terminates_the_buffer() {
	for v in valid_code_points {
		mut buf := [u8(0xaa), 0xaa, 0xaa, 0xaa, 0xaa]!
		s := unsafe { utf32_to_str_no_malloc(v.code, mut &buf[0]) }
		assert s.bytes() == v.bytes, 'code 0x${v.code:x}'
		assert buf[v.bytes.len] == 0, 'code 0x${v.code:x}'
	}
	for code in invalid_code_points {
		mut buf := [u8(0xaa), 0xaa, 0xaa, 0xaa, 0xaa]!
		s := unsafe { utf32_to_str_no_malloc(code, mut &buf[0]) }
		assert s.bytes() == replacement_bytes, 'code 0x${code:x}'
		assert buf[3] == 0, 'code 0x${code:x}'
	}
}

fn test_utf32_to_str() {
	for v in valid_code_points {
		assert utf32_to_str(v.code).bytes() == v.bytes, 'code 0x${v.code:x}'
	}
	for code in invalid_code_points {
		assert utf32_to_str(code).bytes() == replacement_bytes, 'code 0x${code:x}'
	}
}

fn test_rune_to_string_conversions_agree() {
	mut codes := []u32{}
	mut expected := [][]u8{}
	for v in valid_code_points {
		codes << v.code
		expected << v.bytes
	}
	for code in invalid_code_points {
		codes << code
		expected << replacement_bytes
	}
	for i, code in codes {
		r := rune(code)
		want := expected[i]
		assert r.str().bytes() == want, 'code 0x${code:x}'
		assert '${r}'.bytes() == want, 'code 0x${code:x}'
		assert r.bytes() == want, 'code 0x${code:x}'
		assert [r].string().bytes() == want, 'code 0x${code:x}'
		assert r.repeat(1).bytes() == want, 'code 0x${code:x}'
		mut twice := want.clone()
		twice << want
		assert r.repeat(2).bytes() == twice, 'code 0x${code:x}'
	}
}

fn test_an_invalid_rune_does_not_disturb_its_neighbours() {
	s := [rune(`a`), 0xd800, `€`, 0x110000, `😀`].string()
	mut want := [u8(`a`)]
	want << replacement_bytes
	want << '€'.bytes()
	want << replacement_bytes
	want << '😀'.bytes()
	assert s.bytes() == want
	// The result is valid UTF-8: decoding it gives U+FFFD for each invalid rune.
	assert s.runes() == [rune(`a`), 0xfffd, `€`, 0xfffd, `😀`]
}

struct WideCase {
	units []u16  // UTF-16 code units
	hex   string // the bytes that the resulting string has to hold
}

const wide_cases = [
	// A high surrogate followed by a low surrogate is one code point.
	WideCase{
		units: [u16(0xd83d), 0xde00]
		hex:   'f09f9880'
	},
	WideCase{
		units: [u16(0xd800), 0xdc00] // the first pair, U+10000
		hex:   'f0908080'
	},
	WideCase{
		units: [u16(0xdbff), 0xdfff] // the last pair, U+10FFFF
		hex:   'f48fbfbf'
	},
	WideCase{
		units: [u16(`a`), u16(`b`), 0xd83d, 0xde00] // a pair at the end of the input
		hex:   '6162f09f9880'
	},
	WideCase{
		units: [u16(0xd83d), 0xde00, u16(`a`)]
		hex:   'f09f988061'
	},
	WideCase{
		units: [u16(0xd83d), 0xde00, 0xd83d, 0xde01] // two pairs
		hex:   'f09f9880f09f9881'
	},
	// An unpaired surrogate is kept in its 3 byte form, like wtf8_from_wide does.
	WideCase{
		units: [u16(0xd83d)] // a lone high surrogate, which is also the last unit
		hex:   'eda0bd'
	},
	WideCase{
		units: [u16(0xde00)] // a lone low surrogate
		hex:   'edb880'
	},
	WideCase{
		units: [u16(`a`), 0xd83d, u16(`b`)]
		hex:   '61eda0bd62'
	},
	WideCase{
		units: [u16(0xde00), 0xd83d] // a low surrogate followed by a high one
		hex:   'edb880eda0bd'
	},
	WideCase{
		units: [u16(0xd83d), 0xd83d, 0xde00] // a lone high surrogate, then a pair
		hex:   'eda0bdf09f9880'
	},
	// The Basic Multilingual Plane is unchanged.
	WideCase{
		units: [u16(`A`), 0xe9, 0x20ac, 0xd7ff, 0xe000, 0xffff]
		hex:   '41c3a9e282aced9fbfee8080efbfbf'
	},
	WideCase{
		units: []u16{}
		hex:   ''
	},
]

fn test_string_from_wide2_decodes_surrogate_pairs() {
	for c in wide_cases {
		s := unsafe { string_from_wide2(c.units.data, c.units.len) }
		assert s.hex() == c.hex, c.units.str()
	}
}

fn test_string_from_wide_decodes_surrogate_pairs() {
	for c in wide_cases {
		mut terminated := c.units.clone()
		terminated << u16(0)
		s := unsafe { string_from_wide(terminated.data) }
		assert s.hex() == c.hex, c.units.str()
	}
}

fn test_string_from_wide2_stops_at_the_given_length() {
	units := [u16(`a`), 0xd83d, 0xde00, u16(`b`)]
	// The low surrogate is outside of the given length: the high one is unpaired.
	assert unsafe { string_from_wide2(units.data, 2) }.hex() == '61eda0bd'
	assert unsafe { string_from_wide2(units.data, 3) }.hex() == '61f09f9880'
	assert unsafe { string_from_wide2(units.data, 4) } == 'a😀b'
}

fn test_string_from_wide_keeps_text_of_the_basic_multilingual_plane() {
	for text in ['', 'abc 123', 'Проба', 'é € 中文 한국어'] {
		mut units := []u16{}
		for r in text.runes() {
			units << u16(r)
		}
		assert unsafe { string_from_wide2(units.data, units.len) } == text
		units << u16(0)
		assert unsafe { string_from_wide(units.data) } == text
	}
}
