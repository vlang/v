// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

// string.bytes() and pointer-free single-element literals skip zeroing storage they copy
// over completely. Contents, metadata and independence must match zeroed allocations.
fn reference_bytes(s string) []u8 {
	mut out := []u8{len: s.len}
	for i in 0 .. s.len {
		out[i] = s[i]
	}
	return out
}

fn test_bytes_contents_and_metadata() {
	for n in [0, 1, 2, 7, 15, 16, 17, 31, 32, 33, 255, 4096, 65537] {
		mut raw := []u8{len: n}
		for i in 0 .. n {
			raw[i] = u8((i * 131 + 7) % 256)
		}
		s := raw.bytestr()
		b := s.bytes()
		assert b == reference_bytes(s), 'n=${n}'
		assert b.len == n
		assert b.cap == n
		zeroed := []u8{len: n}
		assert b.flags == zeroed.flags, 'n=${n}'
		assert b.element_size == 1
	}
}

fn test_bytes_embedded_nul_and_utf8() {
	assert 'a\x00b'.bytes() == [u8(`a`), 0, `b`]
	assert '\x00'.bytes() == [u8(0)]
	assert 'é∑'.bytes() == [u8(0xc3), 0xa9, 0xe2, 0x88, 0x91]
	assert ''.bytes() == []u8{}
}

fn test_bytes_result_is_independent() {
	s := 'hello world'
	mut a := s.bytes()
	mut b := s.bytes()
	a[0] = `H`
	assert s == 'hello world'
	assert b[0] == `h`
	b << `!`
	b << `?`
	assert b.bytestr() == 'hello world!?'
	assert a.bytestr() == 'Hello world'
	c := a.clone()
	a[1] = `E`
	assert c.bytestr() == 'Hello world'
	a.clear()
	assert a.len == 0
	assert s.bytes().bytestr() == s
}

fn test_bytes_grow_after_full_copy() {
	mut b := 'abc'.bytes()
	for _ in 0 .. 1000 {
		b << `x`
	}
	assert b.len == 1003
	assert b[..3].bytestr() == 'abc'
	assert b[3..].all(it == `x`)
}

fn test_single_element_noscan_literal() {
	for x in [0, 1, -5, 1 << 40] {
		mut a := [x]
		assert a.len == 1
		assert a.cap == 1
		assert a[0] == x
		a << 7
		assert a == [x, 7]
	}
	f := 2.5
	assert [f] == [2.5]
	c := u8(9)
	mut bs := [c]
	bs << 1
	assert bs == [u8(9), 1]
}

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

fn has_utf8_bytes(s string, expected []u8) bool {
	if s.len != expected.len {
		return false
	}
	for i, byte in expected {
		if s[i] != byte {
			return false
		}
	}
	return true
}

fn test_utf32_to_str_no_malloc_terminates_the_buffer() {
	for v in valid_code_points {
		mut buf := [u8(0xaa), 0xaa, 0xaa, 0xaa, 0xaa]!
		s := unsafe { utf32_to_str_no_malloc(v.code, mut &buf[0]) }
		assert has_utf8_bytes(s, v.bytes), 'code 0x${v.code:x}'
		assert buf[v.bytes.len] == 0, 'code 0x${v.code:x}'
	}
	for code in invalid_code_points {
		mut buf := [u8(0xaa), 0xaa, 0xaa, 0xaa, 0xaa]!
		s := unsafe { utf32_to_str_no_malloc(code, mut &buf[0]) }
		assert has_utf8_bytes(s, replacement_bytes), 'code 0x${code:x}'
		assert buf[3] == 0, 'code 0x${code:x}'
	}
}

fn test_utf32_to_str() {
	for v in valid_code_points {
		assert has_utf8_bytes(utf32_to_str(v.code), v.bytes), 'code 0x${v.code:x}'
	}
	for code in invalid_code_points {
		assert has_utf8_bytes(utf32_to_str(code), replacement_bytes), 'code 0x${code:x}'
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
		assert has_utf8_bytes(r.str(), want), 'code 0x${code:x}'
		assert has_utf8_bytes('${r}', want), 'code 0x${code:x}'
		assert r.bytes() == want, 'code 0x${code:x}'
		assert has_utf8_bytes([r].string(), want), 'code 0x${code:x}'
		assert has_utf8_bytes(r.repeat(1), want), 'code 0x${code:x}'
		mut twice := want.clone()
		twice << want
		assert has_utf8_bytes(r.repeat(2), twice), 'code 0x${code:x}'
	}
}

fn test_an_invalid_rune_does_not_disturb_its_neighbours() {
	s := [rune(`a`), 0xd800, `€`, 0x110000, `😀`].string()
	mut want := [u8(`a`)]
	want << replacement_bytes
	want << '€'.bytes()
	want << replacement_bytes
	want << '😀'.bytes()
	assert has_utf8_bytes(s, want)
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

fn test_buf_to_str() {
	s := 'abc'
	aview := unsafe { reuse_string_as_data(s) }
	dump(aview)
	assert aview == [u8(97), 98, 99]
	assert voidptr(aview.data) == voidptr(s.str)
	assert aview.len == s.len
}

fn test_str_to_buf() {
	a := [u8(88), 55, 77]
	sview := unsafe { reuse_data_as_string(a) }
	dump(sview)
	assert sview == 'X7M'
	assert voidptr(sview.str) == voidptr(a.data)
	assert sview.len == a.len
}

fn test_empty_string() {
	assert ''.trim_indent() == ''
}

fn test_blank_string() {
	assert '   \t'.trim_indent() == ''
}

fn test_multiline_blank_string() {
	assert '
	\t
'.trim_indent() == ''
}

fn test_zero_indentation() {
	assert 'abc
def'.trim_indent() == 'abc\ndef'
}

fn test_zero_indentation_and_blank_first_and_last_lines() {
	assert '
abc
def
'.trim_indent() == 'abc\ndef'
}

fn test_common_case_tabbed() {
	assert '
		abc
		def
	'.trim_indent() == 'abc\ndef'
}

fn test_common_case_spaced() {
	assert '
        abc
        def
	'.trim_indent() == 'abc\ndef'
}

fn test_common_case_tabbed_with_middle_blank_like() {
	assert '
		abc

		def
	'.trim_indent() == 'abc\n\ndef'
}

fn test_common_case_tabbed_with_blank_first_line() {
	assert '    \t
		abc
		def
	'.trim_indent() == 'abc\ndef'
}

fn test_common_case_tabbed_with_blank_first_and_last_line() {
	assert '    \t
		abc
		def
    \t	'.trim_indent() == 'abc\ndef'
}

fn test_html() {
	assert '
		<!doctype html>
		<html lang="en">
		<head>
		</head>
		<body>
			<p>
				Hello, World!
			</p>
		</body>
		</html>
	'.trim_indent() == '<!doctype html>
<html lang="en">
<head>
</head>
<body>
	<p>
		Hello, World!
	</p>
</body>
</html>'
}

fn test_broken_html() {
	assert '
		<!doctype html>
		<html lang="en">
		<head>
		</head>
	<body>
			<p>
				Hello, World!
			</p>
		</body>
		</html>
	'.trim_indent() == '	<!doctype html>
	<html lang="en">
	<head>
	</head>
<body>
		<p>
			Hello, World!
		</p>
	</body>
	</html>'
}

fn test_doc_example() {
	st := '
     Hello there,
     this is a string,
     all the leading indents are removed
     and also the first and the last lines if they are blank
'.trim_indent()
	assert st == 'Hello there,
this is a string,
all the leading indents are removed
and also the first and the last lines if they are blank'
}

fn test_is_title_ignores_repeated_spaces() {
	assert 'Hello  World'.is_title()
	assert ' Hello World '.is_title()
	assert 'hello  world'.title().is_title()
	assert !'Hello  world'.is_title()
	assert !''.is_title()
	assert !'   '.is_title()
}
