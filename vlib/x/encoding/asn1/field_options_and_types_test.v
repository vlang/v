// Copyright (c) 2022, 2024 blackshirt. All rights reserved.
// Use of this source code is governed by a MIT License
// that can be found in the LICENSE file.
module asn1

import os
import strings
import time

fn test_serialize_utctime_basic() ! {
	inp := '191215190210Z'

	exp := [u8(0x17), 0x0D, 49, 57, 49, 50, 49, 53, 49, 57, 48, 50, 49, 48, 90]

	ut := UtcTime.new(inp)!
	out := encode(ut)!

	assert out == exp

	// back
	back, pos := UtcTime.decode(out)!
	assert pos == out.len
	assert back.tag().tag_number() == int(TagType.utctime)
	assert back == ut
	assert back.value == inp
}

fn test_utctime_uses_fixed_centuries() ! {
	for input, year in {
		'500101000000Z': 1950
		'991231235959Z': 1999
		'000229120000Z': 2000
		'491231235959Z': 2049
	} {
		utc := UtcTime.new(input)!
		parsed := utc.into_utctime()!
		assert parsed.year == year
		assert UtcTime.from_time(parsed)!.value == input
	}
}

fn test_create_utctime_from_std_time() ! {
	now := time.new(year: 2024, month: 11, day: 13, hour: 17, minute: 45, second: 50)

	utb := UtcTime.from_time(now)!
	utc := UtcTime.from_time(now)!

	assert utb.value == utc.value

	tt := utc.into_utctime()!
	assert now == tt

	inp := '191215190210Z'
	t_inp := UtcTime.new(inp)!
	t_inp_utc := t_inp.into_utctime()!

	// time to UtcTime back
	tinp_back := UtcTime.from_time(t_inp_utc)!
	assert tinp_back.value == inp
}

fn test_create_utctime_from_std_time_with_negative_offset() ! {
	tz := os.getenv('TZ')
	os.setenv('TZ', 'utc 1', true)

	defer {
		os.setenv('TZ', tz, true)
	}

	now := time.new(year: 2024, month: 11, day: 13, hour: 17, minute: 45, second: 50)
	UtcTime.from_time(now)!
}

fn test_serialize_utctime_error_without_z() ! {
	// this input does not contains zulu 'Z' part
	inp := '191215190210'

	UtcTime.new(inp) or {
		assert err == error('UtcTime: fail on validate utctime')
		return
	}
	assert false, 'expected UtcTime.new to reject a value without the Z suffix'
}

fn test_serialize_utctime_error_month() ! {
	// the month part is > 12
	inp := '191815190210Z'

	UtcTime.new(inp) or {
		assert err == error('UtcTime: fail on validate utctime')
		return
	}
	assert false, 'expected UtcTime.new to reject an invalid month'
}

fn test_serialize_utctime_error_day() ! {
	// the day part is > 30
	inp := '191235190210Z'

	UtcTime.new(inp) or {
		assert err == error('UtcTime: fail on validate utctime')
		return
	}
	assert false, 'expected UtcTime.new to reject an invalid day'
}

fn test_serialize_decode_generalizedtime() ! {
	s := '20100102030405Z'

	exp := [u8(0x18), 0x0f, 50, 48, 49, 48, 48, 49, 48, 50, 48, 51, 48, 52, 48, 53, 90]

	gt := GeneralizedTime.new(s)!
	out := encode(gt)!
	assert out == exp

	// back
	back, pos := GeneralizedTime.decode(out)!
	assert pos == out.len

	assert back == gt
	assert back.value == s
	assert back.tag().tag_number() == int(TagType.generalizedtime)
}

fn test_create_generalizedtime_from_std_time() ! {
	now := time.new(year: 2024, month: 11, day: 13, hour: 17, minute: 45, second: 50)

	gtb := GeneralizedTime.from_time(now)!
	gtc := GeneralizedTime.from_time(now)!

	assert gtb.value == gtc.value
	assert gtb.value == '20241113174550Z'
	assert gtc.value == '20241113174550Z'

	tt := gtc.into_utctime()!
	assert now == tt

	s := '20100102030405Z'
	gt := GeneralizedTime.new(s)!

	g_utc := gt.into_utctime()!
	g_utc_back := GeneralizedTime.from_time(g_utc)!

	assert g_utc_back.value == s
}

fn test_create_generalizedtime_from_std_time_with_negative_offset() ! {
	tz := os.getenv('TZ')
	os.setenv('TZ', 'utc 1', true)

	defer {
		os.setenv('TZ', tz, true)
	}

	now := time.new(year: 2024, month: 11, day: 13, hour: 17, minute: 45, second: 50)
	GeneralizedTime.from_time(now)!
}

// test_generalizedtime_rejects_trailing_garbage checks that a value with
// bytes after the terminating `Z` is rejected instead of accepted and
// re-emitted with the garbage intact.
// See https://github.com/vlang/v/issues/30184
fn test_generalizedtime_rejects_trailing_garbage() {
	if _ := GeneralizedTime.new('20240101000000ZZ') {
		assert false, 'GeneralizedTime accepted trailing garbage after Z'
	}
	// the valid form still parses
	gt := GeneralizedTime.new('20240101000000Z')!
	assert gt.value == '20240101000000Z'
	for value in ['20240101000000Z0', '20240101000000Z2024', '20240101000000', '20240101000000z'] {
		if _ := GeneralizedTime.new(value) {
			assert false, 'accepted invalid GeneralizedTime ${value}'
		}
	}
}

fn string_fixture_bytes(text string) []u8 {
	// These test fixtures only read bytes backed by string literals.
	return unsafe { text.str.vbytes(text.len) }
}

// BITSTRING Test
//
struct BSTest {
	inp []u8
	pad u8
	out BitString
	err IError
}

fn test_new_bitstring() ! {
	ds := [
		BSTest{string_fixture_bytes('abc'), 8, BitString{}, error('BitString: bad pad bits or zero length')},
		BSTest{[]u8{}, 2, BitString{}, error('BitString: bad pad bits or zero length')},
		BSTest{[u8(0xff)], 1, BitString{}, error('BitString: bad args')},
		BSTest{[u8(0xff)], 0, BitString{
			data: [u8(0xff)]
			pad:  0
		}, none},
		BSTest{[u8(0xfe)], 0, BitString{
			data: [u8(0xfe)]
			pad:  0
		}, none},
		BSTest{[u8(0x8e)], 0, BitString{
			data: [u8(0x8e)]
			pad:  0
		}, none},
		BSTest{[u8(0x88)], 0, BitString{
			data: [u8(0x88)]
			pad:  0
		}, none},
		BSTest{[u8(0x03), 0x02, 0x00, 0x20], 0, BitString{
			data: [u8(0x03), 0x02, 0x00, 0x20]
			pad:  0
		}, none},
		BSTest{[u8(0x03), 0x02, 0x05, 0x80], 5, BitString{
			data: [u8(0x03), 0x02, 0x05, 0x80]
			pad:  5
		}, none},
	]!
	for c in ds {
		out := BitString.new_with_pad(c.inp, c.pad) or {
			assert err == c.err
			continue
		}

		assert out == c.out
	}
}

struct BSParse {
	inp []u8
	src []u8
	pad u8
	err IError
}

fn test_serialize_and_decode_bitstring() ! {
	ds := [
		// from rust-asn1
		BSParse{[u8(0x03), 0x01, 0x00], []u8{}, 0, none},
		BSParse{[u8(0x03), 0x02, 0x07, 0x00], [u8(0)], 7, none},
		BSParse{[u8(0x03), 0x02, 0x07, 0x80], [u8(0x80)], 7, none},
		BSParse{[u8(0x03), 0x03, 0x04, 0x81, 0xf0], [u8(0x81), 0xf0], 4, none},
		BSParse{[u8(0x03), 0x00], []u8{}, 0, error('BitString: zero length bit string')},
		// bad length
		BSParse{[u8(0x03), 0x02, 0x07, 0x01], [u8(0x81)], 0, error('BitString: bad args')},
		// bad args
		BSParse{[u8(0x03), 0x02, 0x07, 0x40], [u8(0x81)], 0, error('BitString: bad args')},
		// bad args
		BSParse{[u8(0x03), 0x02, 0x08, 0x00], [u8(0x81)], 0, error('BitString: bad pad bits or zero length')},
		// bad args
	]!
	for i, c in ds {
		bs, idx := BitString.decode(c.inp) or {
			assert err == c.err
			continue
		}
		assert idx == c.inp.len

		assert bs.tag().tag_number() == int(TagType.bitstring)

		// b := new_bitstring_with_pad(c.src, c.pad)!
		b := BitString.new_with_pad(c.src, c.pad)!
		// b is Encoder, so lets smart cast it to real
		assert bs == b

		// back
		s := encode(b)!

		assert s == c.inp
	}
}

// This data is taken from https://learn.microsoft.com/en-us/windows/win32/seccertenroll/about-bit-string
// 0299:    03 81 81           ; BIT_STRING (81 Bytes)
// 029c:       00
// 029d:       47 eb 99 5a df 9e 70 0d  fb a7 31 32 c1 5f 5c 24
// 02ad:       c2 e0 bf c6 24 af 15 66  0e b8 6a 2e ab 2b c4 97
// 02bd:       1f e3 cb dc 63 a5 25 ec  c7 b4 28 61 66 36 a1 31
// 02cd:       1b bf dd d0 fc bf 17 94  90 1d e5 5e c7 11 5e c9
// 02dd:       55 9f eb a3 3e 14 c7 99  a6 cb ba a1 46 0f 39 d4
// 02ed:       44 c4 c8 4b 76 0e 20 5d  6d a9 34 9e d4 d5 87 42
// 02fd:       eb 24 26 51 14 90 b4 0f  06 5e 52 88 32 7a 95 20
// 030d:       a0 fd f7 e5 7d 60 dd 72  68 9b f5 7b 05 8f 6d 1e
fn test_bitstring_from_bytes_arrays() ! {
	data := [u8(0x03), 0x81, 0x81, 0x00, 0x47, 0xeb, 0x99, 0x5a, 0xdf, 0x9e, 0x70, 0x0d, 0xfb,
		0xa7, 0x31, 0x32, 0xc1, 0x5f, 0x5c, 0x24, 0xc2, 0xe0, 0xbf, 0xc6, 0x24, 0xaf, 0x15, 0x66,
		0x0e, 0xb8, 0x6a, 0x2e, 0xab, 0x2b, 0xc4, 0x97, 0x1f, 0xe3, 0xcb, 0xdc, 0x63, 0xa5, 0x25,
		0xec, 0xc7, 0xb4, 0x28, 0x61, 0x66, 0x36, 0xa1, 0x31, 0x1b, 0xbf, 0xdd, 0xd0, 0xfc, 0xbf,
		0x17, 0x94, 0x90, 0x1d, 0xe5, 0x5e, 0xc7, 0x11, 0x5e, 0xc9, 0x55, 0x9f, 0xeb, 0xa3, 0x3e,
		0x14, 0xc7, 0x99, 0xa6, 0xcb, 0xba, 0xa1, 0x46, 0x0f, 0x39, 0xd4, 0x44, 0xc4, 0xc8, 0x4b,
		0x76, 0x0e, 0x20, 0x5d, 0x6d, 0xa9, 0x34, 0x9e, 0xd4, 0xd5, 0x87, 0x42, 0xeb, 0x24, 0x26,
		0x51, 0x14, 0x90, 0xb4, 0x0f, 0x06, 0x5e, 0x52, 0x88, 0x32, 0x7a, 0x95, 0x20, 0xa0, 0xfd,
		0xf7, 0xe5, 0x7d, 0x60, 0xdd, 0x72, 0x68, 0x9b, 0xf5, 0x7b, 0x05, 0x8f, 0x6d, 0x1e]

	bs, idx := BitString.decode(data)!
	assert idx == data.len

	assert bs.tag().tag_number() == int(TagType.bitstring)
	assert bs.bytes_len() == 0x81
	assert bs.pad == 0x00

	// serializes bitstring back
	bs_back := encode(bs)!
	assert bs_back == data

	// with decode
	bsd := decode(data)!
	assert bsd.tag() == bs.tag()
	assert bsd.payload()! == bs.payload()!

	// with parse
	mut p := Parser.new(data)
	bs_parse := BitString.parse(mut p)!
	assert bs_parse.tag() == bs.tag()
	assert bs_parse.payload()! == bs.payload()!
}

// test for BitString from binary string
struct BinaryStringTest {
	bits string
	out  []u8
	err  IError
}

const binstring_data = [
	// empty bit string
	BinaryStringTest{'', [u8(0x03), 0x01, 0x00], none},
	// malformed bit string
	BinaryStringTest{'aaa', []u8{}, error('not valid bit string')},
	// taken examples from internet
	BinaryStringTest{'011010001', [u8(0x03), 0x03, 0x07, 0x68, 0x80], none},
	BinaryStringTest{'101100001001', [u8(0x03), 0x03, 0x04, 0xb0, 0x90], none},
	BinaryStringTest{'011011100101110111', [u8(0x03), 0x04, 0x06, 0x6e, 0x5d, 0xc0], none},
]!

fn test_bitstring_from_binary_string() ! {
	for item in binstring_data {
		bs := BitString.from_binary_string(item.bits) or {
			assert err == item.err
			continue
		}
		out := encode(bs)!
		assert out == item.out
	}
}

struct OctetStringTest {
	inp string
	exp []u8
	err IError
}

fn test_octetstring_handling() ! {
	data := [
		OctetStringTest{'', [u8(0x04), 0x00], none},
		OctetStringTest{'abc', [u8(0x04), 0x03, 97, 98, 99], none},
	]!

	for o in data {
		octets := OctetString.new(o.inp)!
		out := encode(octets) or {
			assert err == o.err
			continue
		}
		assert out == o.exp

		outback, _ := OctetString.decode(out)!
		assert outback.value == o.inp
	}
}

struct IA5StringTest {
	src string
	out []u8
	err IError
}

fn test_ia5string_handling() ! {
	data := [
		IA5StringTest{'test', [u8(22), 4, 116, 101, 115, 116], none},
		IA5StringTest{'abc', string_fixture_bytes('\x16\x03abc'), none},
		IA5StringTest{`🚀`.str(), []u8{}, error('IA5String: contains non-ascii chars')},
		IA5StringTest{')', string_fixture_bytes('\x16\x01)'), none},
		IA5StringTest{'\x13\x03ab\x00', string_fixture_bytes('\x16\x05\x13\x03ab\x00'), none},
	]!

	for c in data {
		s := IA5String.new(c.src) or {
			assert err == c.err
			continue
		}
		out := encode(s) or {
			assert err == c.err
			continue
		}
		assert out == c.out

		// unpack back
		mut p := Parser.new(out)
		ret := IA5String.parse(mut p) or {
			assert err == c.err
			continue
		}

		assert ret.tag().tag_number() == 22
		assert ret.tag().tag_class() == TagClass.universal
		assert ret.tag().is_constructed() == false
	}
}

fn test_ascii_strings_decode_control_characters() ! {
	for tag in [u8(0x16), 0x1b] {
		encoded := [tag, u8(5), 0, 9, 10, 13, 127]
		decoded := decode(encoded)!
		assert encode(decoded)! == encoded
		for invalid in [u8(0x80), 0xff] {
			if _ := decode([tag, u8(1), invalid]) {
				assert false, 'accepted non-ASCII byte'
			}
		}
	}
}

fn test_ascii_strings_round_trip_all_seven_bit_values() ! {
	text := []u8{len: 128, init: u8(index)}.bytestr()
	ia5 := IA5String.new(text)!
	assert (decode(encode(ia5)!)! as IA5String).value == text
	general := GeneralString.new(text)!
	assert (decode(encode(general)!)! as GeneralString).value == text
}

// VisibleString
struct VisibleTest {
	inp string
	out []u8
	err IError
}

fn test_visible_string_handling() {
	vb := [
		VisibleTest{'', [u8(26), 0], none},
		VisibleTest{'abc', [u8(26), 0x03, 97, 98, 99], none},
		VisibleTest{'abc\x1A', [u8(26), 0x03, 97, 98, 99, 26], error('VisibleString: contains control chars')},
		VisibleTest{'abc\x5A', [u8(26), 0x04, 97, 98, 99, 0x5a], none},
	]!

	for i, c in vb {
		vs := VisibleString.new(c.inp) or {
			assert err == c.err
			continue
		}
		mut out := encode(vs) or {
			assert err == c.err
			continue
		}

		assert out == c.out

		// back
		vsback, idx := VisibleString.decode(out) or {
			assert err == c.err
			continue
		}

		assert idx == out.len
		assert vsback.tag().tag_number() == int(TagType.visiblestring)
		assert vsback.value == c.inp
	}
}

// UTFString test
struct UTF8StringTest {
	s   string
	out []u8
	err IError
}

fn test_uf8string_handling() ! {
	data := [
		UTF8StringTest{'test', [u8(12), 4, 116, 101, 115, 116], none},
		UTF8StringTest{'abc', string_fixture_bytes('\x0c\x03abc'), none},
		// rocket := `🚀` was rune, single unicode, rocket.bytes() = [240, 159, 154, 128]
		UTF8StringTest{`🚀`.str(), [u8(12), 4, 240, 159, 154, 128], none},
		UTF8StringTest{')', string_fixture_bytes('\x0c\x01)'), none},
		UTF8StringTest{'\x13\x03ab\x00', [u8(12), 5, 19, 3, 97, 98, 0], none},
		UTF8StringTest{'Test User 1', string_fixture_bytes('\x0c\x0bTest User 1'), none},
		// invalid utf8 string, emoji with removed first and fifth byte
		UTF8StringTest{'🐶🐶🐶🚀'.substr(0, 5), []u8{}, error('Utf8String: invalid UTF-8 string')},
	]!

	for c in data {
		us := Utf8String.new(c.s) or {
			assert err == c.err
			continue
		}
		out := encode(us) or {
			assert err == c.err
			continue
		}
		assert out == c.out

		uss, _ := Utf8String.decode(out)!
		assert uss.tag().tag_number() == int(TagType.utf8string)
		assert uss.value == c.s
	}
}

fn test_encode_decode_numericstring_basic() {
	str := '98'
	exp := [u8(0x12), 0x02, 57, 56]

	ns := NumericString.new(str)!
	out := encode(ns)!
	assert out == exp

	// decode back
	nsback, _ := NumericString.decode(out)!

	assert nsback.tag().tag_class() == .universal
	assert nsback.tag().is_constructed() == false
	assert nsback.tag().tag_number() == int(TagType.numericstring)
	assert nsback.value == str
}

fn test_encode_decode_numericstring_advanced() ! {
	digits := '12345'
	for i, size in [1, 10, 128, 256, 65536]! {
		s := strings.repeat(digits[i], size)
		length := Length.new(size)!
		mut expected := []u8{cap: 1 + length.length_size()! + size}
		expected << u8(TagType.numericstring)
		length.encode(mut expected)!
		expected << s.bytes()

		ns := NumericString.new(s)!
		out := encode(ns)!
		assert out == expected

		back, _ := NumericString.decode(out)!
		assert back.value == s
	}
}

// Tests case for PrintableString
fn test_encode_printablestring_basic() ! {
	s := 'xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx'

	ps := PrintableString.new(s)!
	buf := encode(ps)!

	mut out := [u8(0x13)]
	length := [u8(0x81), u8(s.len)]
	out << length
	out << s.bytes()
	// dump(out)
	assert out == buf

	psback, _ := PrintableString.decode(buf)!
	assert psback.tag().tag_number() == int(TagType.printablestring)
	assert psback.tag().tag_class() == .universal

	assert psback.value == s
}

struct EncodingTest[T] {
	input T
	exp   []u8
}

fn test_encode_printablestring_generic() {
	data := [
		// from dart asn1lib test
		EncodingTest[string]{'TheTestString', [u8(0x13), 13, 84, 104, 101, 84, 101, 115, 116, 83,
			116, 114, 105, 110, 103]},
		EncodingTest[string]{'Test User 1', [u8(0x13), 0x0b, 84, 101, 115, 116, 32, 85, 115, 101,
			114, 32, 49]},
	]!

	for t in data {
		ps := PrintableString.new(string(t.input))!
		out := encode(ps)!
		// out := serialize_printablestring(string(t.input))!
		assert out == t.exp

		// decode back
		psback, _ := PrintableString.decode(out)!

		assert psback.value == t.input
		assert psback.tag().tag_number() == int(TagType.printablestring)
		assert psback.tag().is_constructed() == false
	}
}

struct StringOption {
	src         string
	cls         string
	tagnum      int
	mode        string
	inner       string
	optional    bool
	has_default bool
	err         IError
}

fn test_parse_string_option() ! {
	data := [
		// should parseable
		StringOption{'application:20;explicit;inner:5', 'application', 20, 'explicit', '5', false, false, none},
		StringOption{'private:0x20;implicit;inner:5', 'private', 32, 'implicit', '5', false, false, none},
		StringOption{'context_specific:0x20;implicit;inner:5', 'context_specific', 32, 'implicit', '5', false, false, none},
		StringOption{'private:0x20;implicit;inner:5; optional', 'private', 32, 'implicit', '5', true, false, none},
		StringOption{'private:0x20;implicit;inner:5; has_default', 'private', 32, 'implicit', '5', false, true, none},
		StringOption{'private:0x20;implicit;inner:5; optional; has_default', 'private', 32, 'implicit', '5', true, true, none},
		// not parseable
		// Without mode or inner
		StringOption{'application:20', 'application', 0, '', '5', false, false, error('Invalid zonk or uncorerct mode value')},
		StringOption{'application:20; inner:4', 'application', 0, '', '0', false, false, error('Invalid zonk or uncorerct mode value')},
		StringOption{'application:20; implicit', 'application', 0, '', '0', false, false, error('You provides incorrect inner number')},
		StringOption{'implicit;inner:33', '', -1, 'implicit', '33', false, false, error('You provides incorrect inner number')},
	]!
	for i, item in data {
		// dump(i)
		fo := FieldOptions.from_string(item.src) or {
			assert err == item.err
			continue
		}
		assert fo.cls == item.cls
		assert fo.tagnum == item.tagnum
		assert fo.optional == item.optional
		assert fo.has_default == item.has_default
		assert fo.mode == item.mode
		assert fo.inner == item.inner
	}
}

struct TagMarker {
	attr string
	cls  string
	num  int
	err  IError
}

fn test_tag_marker_parsing() ! {
	data := [
		// normal
		TagMarker{'application:100', 'application', 100, none},
		TagMarker{'context_specific:100', 'context_specific', 100, none},
		// normal with hex number
		TagMarker{'private:0x54', 'private', 0x54, none},
		// normal with spaces should be allowed
		TagMarker{'application: 0x20', 'application', 0x20, none},
		TagMarker{'    application   : 0x20    ', 'application', 0x20, none},
		// universal should not allowed
		TagMarker{'universal:0x5f', 'universal', 0x5f, error('not a tag marker')},
		// bad tag key should error
		TagMarker{'embuh: 0x20', '', 0x20, error('not a tag marker')},
		TagMarker{'private_embuh: 0x20', '', 0x20, error('bad tag name')},
		// key without number also error
		TagMarker{'private_embuh', '', 0, error('bad tag marker length')},
		TagMarker{'private:', 'private', 0, error('bad tag number')},
		TagMarker{'private:bb', 'private', 0, error('bad tag number')},
	]!
	for item in data {
		k, v := parse_tag_marker(item.attr) or {
			assert err == item.err
			continue
		}
		assert k == item.cls
		assert v.int() == item.num
	}
}

struct ModeMarker {
	attr  string
	value string
	err   IError
}

fn test_mode_marker_parsing() ! {
	data := [
		// the normal right thing
		ModeMarker{'explicit', 'explicit', none},
		ModeMarker{'implicit', 'implicit', none},
		// with spaces is allowed
		ModeMarker{'    implicit ', 'implicit', none},
		ModeMarker{'    explicit    ', 'explicit', none},
		// bad key or value
		ModeMarker{'xx_implicit', '', error('not mode marker')},
		ModeMarker{'implicitkey', '', error('bad mode value')},
		ModeMarker{'exoplicit implicit', '', error('not mode marker')},
	]!
	for i, item in data {
		// dump(i)
		v := parse_mode_marker(item.attr) or {
			assert err == item.err
			continue
		}
		assert valid_mode_value(v) == true
		assert v == item.value
	}
}

struct InnerMarker {
	src    string
	result string
	err    IError
}

fn test_for_inner_tag_marker() ! {
	data := [InnerMarker{'', '', error('not inner tag marker')}, InnerMarker{'inner:0', '0', none},
		InnerMarker{'inner:12', '12', none},
		InnerMarker{'inner:private,true,14', 'private,true,14', none},
		InnerMarker{'inner:universal,true,14', 'universal,true,14', none},
		InnerMarker{'inner:invalid,true,14', '', error('Your first ext inner is not extended cls')}]!
	for i, item in data {
		// dump(i)
		k, v := parse_inner_tag_marker(item.src) or {
			assert err == item.err
			continue
		}

		assert k == 'inner'
		assert v == item.result
	}
}

struct HasDefaultMarker {
	attr string
	err  IError
}

fn test_has_default_marker_parsing() ! {
	data := [
		HasDefaultMarker{'has_default', none},
		HasDefaultMarker{'  has_default  ', none},
		HasDefaultMarker{'', error('not has_default marker')},
		HasDefaultMarker{'has_default:', error('bad has_default marker')},
		HasDefaultMarker{'has_defaultaa', error('bad has_default marker')},
	]!
	for item in data {
		s := parse_default_marker(item.attr) or {
			assert err == item.err
			continue
		}
		assert valid_default_marker(s) == true
	}
}

struct OptionalMarker {
	attr    string
	valid   bool
	present bool
	err     IError
}

fn test_optional_marker_parsing() ! {
	data := [
		// exactly matching key
		OptionalMarker{'optional', true, false, none},
		OptionalMarker{'optional:    present ', true, true, none},
		// matching key contains spaces is allowed
		OptionalMarker{'optional ', true, false, none},
		OptionalMarker{'      optional ', true, false, none},
		OptionalMarker{'optional:present ', true, true, none},
		// contains another key is not allowed
		OptionalMarker{'optional: true ', false, false, error('Non optional presence bit marker')},
		OptionalMarker{'optional-- ', false, false, error('bad optional key')},
		// this should not allowed
		OptionalMarker{'', false, false, error('not optional marker')},
		OptionalMarker{'optional_aaa', false, false, error('bad optional key')},
		OptionalMarker{'opt', false, false, error('not optional marker')},
		OptionalMarker{'xx_optional_ ', false, false, error('not optional marker')},
	]!
	for i, item in data {
		// dump(i)
		key, prs := parse_optional_marker(item.attr) or {
			assert err == item.err
			continue
		}
		assert valid_optional_key(key) == item.valid
		assert valid_optional_present_bit_marker(prs) == item.present
	}
}

// Coverage for the `*_with_field_options` entry points and the helpers they
// lean on: `encode_with_field_options`, `decode_with_field_options`,
// `unwrap_with_field_options`, `Element.set_default_value`,
// `FieldOptions.install_default` and `new_key_default`. Every byte string below
// was measured on this tree.

// The element used across the table: UTF8String "hi", DER-encoded as
// `0c 02 68 69`.
const wrapped_object = Utf8String{
	value: 'hi'
}

struct EncodeWithFieldOptionsCase {
	// options string handed to FieldOptions.from_string
	opt  string
	want string
}

const encode_with_field_options_cases = [
	// No wrapping: plain DER of the UTF8String.
	EncodeWithFieldOptionsCase{
		opt:  ''
		want: '0c026869'
	},
	// [5] IMPLICIT UTF8String overwrites the tag with 0x85.
	EncodeWithFieldOptionsCase{
		opt:  'context_specific:5;implicit;inner:12'
		want: '85026869'
	},
	// [5] EXPLICIT UTF8String is constructed and holds the inner TLV.
	EncodeWithFieldOptionsCase{
		opt:  'context_specific:5;explicit;inner:0x0c'
		want: 'a5040c026869'
	},
	EncodeWithFieldOptionsCase{
		opt:  'application:4;implicit;inner:12'
		want: '44026869'
	},
	EncodeWithFieldOptionsCase{
		opt:  'private:4;explicit;inner:12'
		want: 'e4040c026869'
	},
]!

fn test_encode_with_field_options_matches_the_plain_and_wrapped_forms() {
	for c in encode_with_field_options_cases {
		fo := FieldOptions.from_string(c.opt) or { FieldOptions{} }
		got := encode_with_field_options(wrapped_object, fo)!
		assert got.hex() == c.want, 'options "${c.opt}": ${got.hex()}, want ${c.want}'
	}
}

fn test_encode_present_optional_uses_inner_encoding() ! {
	mut opt := Optional.new(Boolean.new(true), true)!
	assert opt.encode()! == [u8(0x01), 0x01, 0xff]
	assert encode(opt)! == opt.encode()!
	opt.set_present_bit(false)
	assert opt.encode()!.len == 0
	fo := FieldOptions.from_string('context_specific:5;explicit;inner:12;optional:present')!
	assert encode_with_field_options(wrapped_object, fo)!.hex() == 'a5040c026869'
}

fn test_encode_with_field_options_drops_an_absent_optional() {
	fo := FieldOptions.from_string('optional')!
	got := encode_with_field_options(wrapped_object, fo)!
	assert got.len == 0, 'expected no bytes, got ${got.hex()}'
}

fn test_encode_with_field_options_skips_a_value_equal_to_its_default() {
	mut fo := FieldOptions.from_string('has_default')!
	el := Element(wrapped_object)
	el.set_default_value(mut fo, wrapped_object)!
	got := encode_with_field_options(wrapped_object, fo)!
	assert got.len == 0, 'value equal to the default should not be serialized, got ${got.hex()}'
}

fn test_encode_with_field_options_serializes_a_value_that_differs_from_its_default() {
	mut fo := FieldOptions.from_string('has_default')!
	el := Element(wrapped_object)
	el.set_default_value(mut fo, Utf8String.new('xx')!)!
	got := encode_with_field_options(wrapped_object, fo)!
	assert got.hex() == '0c026869', 'got ${got.hex()}'
}

fn test_encode_with_field_options_rejects_options_without_an_inner_tag() {
	// Built directly: `FieldOptions.from_string` refuses a wrapper without the
	// `inner` part up front, so this is the only way to reach the validator
	// inside `encode_with_field_options`.
	no_inner := FieldOptions{
		cls:    'context_specific'
		tagnum: 5
		mode:   'implicit'
	}
	encode_with_field_options(wrapped_object, no_inner) or {
		assert err.msg() == 'You provides incorrect inner number'
		return
	}
	assert false, 'wrapper options without an inner tag should have failed'
}

fn test_encode_with_field_options_rejects_wrapping_into_the_universal_class() {
	universal := FieldOptions{
		cls:    'universal'
		tagnum: 5
		mode:   'implicit'
		inner:  '12'
	}
	encode_with_field_options(wrapped_object, universal) or {
		assert err.msg() == 'Get unexpected fo.cls value'
		return
	}
	assert false, 'wrapping into the universal class should have failed'
}

fn test_decode_with_field_options_round_trips_the_wrapped_forms() {
	original := Element(wrapped_object)

	implicit_bytes := [u8(0x85), 0x02, 0x68, 0x69]
	got := decode_with_field_options(implicit_bytes, FieldOptions.from_string('context_specific:5;implicit;inner:12')!)!
	assert got.equal(original)

	explicit_bytes := [u8(0xa5), 0x04, 0x0c, 0x02, 0x68, 0x69]
	got2 := decode_with_field_options(explicit_bytes, FieldOptions.from_string('context_specific:5;explicit;inner:0x0c')!)!
	assert got2.equal(original)
}

fn test_decode_with_field_options_rejects_empty_bytes() {
	decode_with_field_options([]u8{}, FieldOptions.from_string('optional')!) or {
		assert err.msg() == 'Empty bytes'
		return
	}
	assert false, 'decode_with_field_options on empty bytes should have failed'
}

fn test_decode_with_field_options_builds_the_optional_placeholder() {
	implicit := FieldOptions.from_string('context_specific:5;implicit;inner:12;optional')!

	// The outer tag matches, so the optional is present and the parser
	// recovers the wrapped UTF8String.
	present := decode_with_field_options([u8(0x85), 0x02, 0x68, 0x69], implicit)!
	assert present.tag().tag_class() == .context_specific
	assert present.tag().tag_number() == 5

	// A non matching tag means the optional is absent: the placeholder is a
	// RawElement holding the expected tag with empty content.
	absent := decode_with_field_options([u8(0x02), 0x01, 0x05], implicit)!
	assert absent.tag().tag_class() == .context_specific
	assert absent.tag().tag_number() == 5
	assert absent.payload()!.len == 0, 'absent payload ${absent.payload()!.hex()}'
}

fn test_present_wrapped_optional_rejects_trailing_data() ! {
	for mode in ['implicit', 'explicit'] {
		options := 'context_specific:5;${mode};inner:12;optional'
		mut encoded := encode_with_options(wrapped_object, '${options}:present')!
		present := decode_with_options(encoded, options)!
		assert encode(present)! == encoded
		encoded << [u8(0x02), 0x01, 0x05]
		if _ := decode_with_options(encoded, options) {
			assert false, 'accepted another element after ${mode} optional'
		}
	}
}

fn test_decode_with_field_options_without_wrapper() ! {
	data := [u8(0x02), 0x01, 0x05]
	for fo in [FieldOptions{}, FieldOptions.from_attrs(['has_default'])!] {
		got := decode_with_field_options(data, fo)!
		assert got.equal(Integer.from_int(5))
		if _ := decode_with_field_options([u8(0x02), 0x01, 0x05, 0x00], fo) {
			assert false, 'accepted trailing data'
		}
	}
}

fn test_unwrap_with_field_options_reverses_the_wrapping() {
	original := Element(wrapped_object)

	implicit := FieldOptions.from_string('context_specific:5;implicit;inner:12')!
	wrapped_implicit := decode(encode_with_field_options(wrapped_object, implicit)!)!
	assert wrapped_implicit.unwrap_with_field_options(implicit)!.equal(original)

	explicit := FieldOptions.from_string('context_specific:5;explicit;inner:0x0c')!
	wrapped_explicit := decode(encode_with_field_options(wrapped_object, explicit)!)!
	assert wrapped_explicit.unwrap_with_field_options(explicit)!.equal(original)
}

fn test_unwrap_with_field_options_leaves_an_unwrapped_element_alone() {
	// An empty `cls` means no unwrapping, so the element comes back as is.
	el := decode([u8(0x0c), 0x02, 0x68, 0x69])!
	assert el.unwrap_with_field_options(FieldOptions{})!.equal(el)
}

fn test_unwrap_with_field_options_rejects_a_universal_element() {
	el := decode([u8(0x0c), 0x02, 0x68, 0x69])!
	fo := FieldOptions.from_string('context_specific:5;implicit;inner:12')!
	// A UTF8String is universal, and unwrapping only applies to wrapped elements.
	el.unwrap_with_field_options(fo) or {
		assert err.msg() == 'you cant unwrap universal element'
		return
	}
	assert false, 'unwrapping a universal element should have failed'
}

// ---------------------------------------------------------------------------
// default value plumbing
// ---------------------------------------------------------------------------

fn test_set_default_value_installs_a_value_with_a_matching_tag() {
	mut fo := FieldOptions.from_string('has_default')!
	el := Element(wrapped_object)
	el.set_default_value(mut fo, wrapped_object)!
	assert fo.default_value != none
	installed := fo.default_value or { Element(Null{}) }
	assert installed.equal(el)
}

fn test_set_default_value_rejects_a_value_with_another_tag() {
	mut fo := FieldOptions.from_string('has_default')!
	el := Element(wrapped_object)
	el.set_default_value(mut fo, Integer.from_int(1)) or {
		assert err.msg() == 'unmatching tag of default value'
		return
	}
	assert false, 'a default value with a different tag should have failed'
}

fn test_set_default_value_requires_the_has_default_flag() {
	mut fo := FieldOptions{}
	el := Element(wrapped_object)
	el.set_default_value(mut fo, wrapped_object) or {
		assert err.msg() == 'you can not install default value when has_default being not set'
		return
	}
	assert false, 'installing a default without has_default should have failed'
}

fn test_install_default_fills_the_optional_default_value_field() {
	mut fo := FieldOptions.from_string('has_default')!
	fo.install_default(wrapped_object, false)!
	installed := fo.default_value or { Element(Null{}) }
	assert installed.equal(Element(wrapped_object))
}

fn test_install_default_rejects_options_without_the_has_default_flag() {
	mut fo := FieldOptions{}
	fo.install_default(wrapped_object, false) or {
		assert err.msg() == 'you can not install default value when has_default being not set'
		return
	}
	assert false, 'install_default without has_default should have failed'
}

fn test_install_default_refuses_to_replace_a_value_without_force() {
	mut fo := FieldOptions.from_string('has_default')!
	fo.install_default(wrapped_object, false)!
	mut rejected := false
	fo.install_default(Utf8String.new('xx')!, false) or {
		rejected = true
		assert err.msg() == 'set force to overide'
	}
	assert rejected, 'a second install_default without force should have failed'
	unchanged := fo.default_value or { Element(Null{}) }
	assert unchanged.equal(Element(wrapped_object))

	fo.install_default(Utf8String.new('xx')!, true)!
	installed := fo.default_value or { Element(Null{}) }
	assert installed.equal(Element(Utf8String.new('xx')!))
}

// ---------------------------------------------------------------------------
// new_key_default
// ---------------------------------------------------------------------------

fn test_new_key_default_returns_an_empty_usable_map() {
	keys := new_key_default()
	assert keys.len == 0, 'a fresh KeyDefault should be empty, got ${keys.len}'

	mut filled := new_key_default()
	filled['a'] = Integer.from_int(1)
	filled['b'] = Integer.from_int(2)
	assert filled.len == 2, 'filled KeyDefault has ${filled.len} entries'
	assert filled['a'].equal(Integer.from_int(1))
	assert filled['b'].equal(Integer.from_int(2))
}

// Coverage for the rarely used wrapper types of this module: `Choice`,
// `Optional`, `Enumerated`, `GeneralString`, `AnyDefinedBy`,
// `ApplicationElement` and `PrivateELement`. All expected values were measured
// on this tree from hand-built inputs.

const integer_five_payload = [u8(0x05)]
const sample_content = [u8(1)]

// ---------------------------------------------------------------------------
// CHOICE
// ---------------------------------------------------------------------------

fn choice_cases() []Element {
	return [Element(Integer.from_int(5)), Element(Integer.from_int(6))]
}

fn test_choice_delegates_tag_and_payload_to_the_chosen_element() {
	el := Integer.from_int(5)
	c := Choice.new(el, choice_cases())!
	assert c.tag().equal(el.tag())
	assert c.tag().tag_number() == int(TagType.integer)
	assert c.tag().tag_class() == .universal
	assert c.payload()! == integer_five_payload, 'payload ${c.payload()!.hex()}'
}

fn test_choice_new_rejects_an_empty_choices_list() {
	Choice.new(Integer.from_int(5), []Element{}) or {
		assert err.msg() == 'bad choices list'
		return
	}
	assert false, 'Choice.new with an empty choices list should have failed'
}

fn test_choice_new_rejects_a_chosen_element_outside_the_choices() {
	Choice.new(Integer.from_int(99), choice_cases()) or {
		assert err.msg() == 'choosen element not within choices list'
		return
	}
	assert false, 'Choice.new with a chosen element outside the list should have failed'
}

fn test_choice_new_rejects_a_choices_list_with_duplicate_entries() {
	duplicates := [Element(Integer.from_int(5)), Element(Integer.from_int(5))]
	Choice.new(Integer.from_int(5), duplicates) or {
		assert err.msg() == 'multiples element within choices matching with choosen element'
		return
	}
	assert false, 'Choice.new with duplicates should have failed'
}

fn test_choice_set_size_bounds_the_choices_list() {
	mut c := Choice.new(Integer.from_int(5), choice_cases())!
	c.set_size(2)!

	c.set_size(256) or {
		assert err.msg() == 'Your size exceed max_choices_size'
		return
	}
	assert false, 'set_size(256) should have been rejected'
}

fn test_choice_set_size_rejects_a_size_smaller_than_the_list() {
	mut c := Choice.new(Integer.from_int(5), choice_cases())!
	c.set_size(1) or {
		assert err.msg() == 'Your choices list exceed size'
		return
	}
	assert false, 'set_size(1) on a two entry list should have been rejected'
}

fn test_choice_choose_swaps_the_chosen_element_within_the_list() {
	mut c := Choice.new(Integer.from_int(5), choice_cases())!
	c.choose(Integer.from_int(6))!
	assert c.payload()! == [u8(0x06)], 'payload after choose: ${c.payload()!.hex()}'

	c.choose(Integer.from_int(7)) or {
		assert err.msg() == 'element not within choices'
		return
	}
	assert false, 'choose() with an element outside the list should have failed'
}

// ---------------------------------------------------------------------------
// OPTIONAL
// ---------------------------------------------------------------------------

fn test_optional_delegates_tag_and_payload_to_the_wrapped_element() {
	el := Integer.from_int(5)
	opt := Optional.new(el, true)!
	assert opt.tag().equal(el.tag())
	assert opt.tag().tag_number() == int(TagType.integer)
	assert opt.payload()! == integer_five_payload, 'payload ${opt.payload()!.hex()}'
}

fn test_optional_new_rejects_a_nested_optional() {
	inner := Optional.new(Integer.from_int(5), true)!
	Optional.new(inner, true) or {
		assert err.msg() == 'recursive optional is not allowed'
		return
	}
	assert false, 'Optional.new of an Optional should have failed'
}

fn test_optional_set_present_bit_then_recovers_the_underlying_element() {
	mut opt := Optional.new(Integer.from_int(5), false)!
	opt.set_present_bit(true)
	// The payload survives the trip through tag/content and parses back.
	el := opt.into_element()!
	assert el.equal(Integer.from_int(5))
	obj := opt.into_object[Integer]()!
	assert obj.as_i64()! == 5
}

fn test_optional_into_object_rejects_a_type_the_element_does_not_hold() {
	opt := Optional.new(Integer.from_int(5), true)!
	opt.into_object[Null]() or {
		assert err.msg() == 'Element el does not holding T}'
		return
	}
	assert false, 'into_object[Null] on an Integer should have failed'
}

// ---------------------------------------------------------------------------
// ENUMERATED
// ---------------------------------------------------------------------------

struct EnumeratedPayloadCase {
	value int
	want  string
}

const enumerated_payload_cases = [
	EnumeratedPayloadCase{
		value: 2
		want:  '02'
	},
	EnumeratedPayloadCase{
		value: -1
		want:  'ff'
	},
	EnumeratedPayloadCase{
		value: 200
		want:  '00c8'
	},
	EnumeratedPayloadCase{
		value: 256
		want:  '0100'
	},
	EnumeratedPayloadCase{
		value: 300
		want:  '012c'
	},
]!

fn test_enumerated_carries_the_universal_tag_ten_in_primitive_form() {
	e := Enumerated.new(2)
	assert e.tag().tag_number() == int(TagType.enumerated)
	assert e.tag().tag_class() == .universal
	assert !e.tag().is_constructed()
	assert e.value == 2
}

fn test_enumerated_payload_uses_minimal_signed_bytes() {
	for c in enumerated_payload_cases {
		e := Enumerated.new(c.value)
		got := e.payload()!
		assert got.hex() == c.want, 'Enumerated(${c.value}).payload(): ${got.hex()}, want ${c.want}'
	}
}

fn test_enumerated_str_formats_the_value() {
	assert '${Enumerated.new(2)}' == 'Enumerated (2)'
	assert '${Enumerated.new(-5)}' == 'Enumerated (-5)'
}

// ---------------------------------------------------------------------------
// GENERALSTRING
// ---------------------------------------------------------------------------

fn test_generalstring_round_trips_ascii_content() {
	g := GeneralString.new('Hello')!
	assert g.tag().tag_number() == int(TagType.generalstring)
	assert g.tag().tag_class() == .universal
	assert g.payload()! == string_fixture_bytes('Hello'), 'payload ${g.payload()!.hex()}'
}

fn test_generalstring_new_rejects_non_ascii_content() {
	GeneralString.new('héllo') or {
		assert err.msg() == 'GeneralString: contains non-ascii chars'
		return
	}
	assert false, 'GeneralString.new with non-ascii content should have failed'
}

fn test_generalstring_str_marks_an_empty_value() {
	assert '${GeneralString.new('Hello')!}' == 'GeneralString (Hello)'
	assert '${GeneralString.new('')!}' == 'GeneralString (<empty>)'
}

// ---------------------------------------------------------------------------
// ANY DEFINED BY
// ---------------------------------------------------------------------------

fn test_any_defined_by_delegates_tag_and_payload_to_its_params() {
	empty := AnyDefinedBy.new(Null{})
	assert empty.tag().tag_number() == int(TagType.null)
	assert empty.payload()!.len == 0, 'payload ${empty.payload()!.hex()}'

	filled := AnyDefinedBy.new(Integer.from_int(5))
	assert filled.tag().tag_number() == int(TagType.integer)
	assert filled.payload()! == integer_five_payload, 'payload ${filled.payload()!.hex()}'
}

// ---------------------------------------------------------------------------
// APPLICATION and PRIVATE class
// ---------------------------------------------------------------------------

fn test_application_element_new_keeps_tag_and_content() {
	tag := Tag.new(.application, true, 4)!
	app := ApplicationElement.new(tag, [u8(1), 2])!
	assert app.tag().equal(tag)
	assert app.tag().tag_class() == .application
	assert app.tag().tag_number() == 4
	assert app.tag().is_constructed()
	assert app.payload()! == [u8(1), 2], 'payload ${app.payload()!.hex()}'
}

fn test_application_element_new_rejects_a_tag_of_another_class() {
	ApplicationElement.new(Tag.new(.private, true, 4)!, sample_content) or {
		assert err.msg() == 'Your tag is not .application'
		return
	}
	assert false, 'ApplicationElement.new with a private tag should have failed'
}

fn test_application_element_from_element_wraps_in_both_modes() {
	el := Integer.from_int(5)

	implicit := ApplicationElement.from_element(el, 4, .implicit)!
	assert implicit.tag().tag_class() == .application
	assert implicit.tag().tag_number() == 4
	// IMPLICIT inherits the constructed bit of the wrapped INTEGER, so it stays primitive.
	assert !implicit.tag().is_constructed()
	assert implicit.payload()! == integer_five_payload, 'implicit payload ${implicit.payload()!.hex()}'

	explicit := ApplicationElement.from_element(el, 4, .explicit)!
	assert explicit.tag().tag_class() == .application
	assert explicit.tag().tag_number() == 4
	// EXPLICIT is always constructed and holds the whole TLV of the inner element.
	assert explicit.tag().is_constructed()
	assert explicit.payload()! == [u8(0x02), 0x01, 0x05], 'explicit payload ${explicit.payload()!.hex()}'
}

fn test_private_element_new_keeps_tag_and_content() {
	tag := Tag.new(.private, true, 4)!
	prv := PrivateELement.new(tag, [u8(3), 4])!
	assert prv.tag().equal(tag)
	assert prv.tag().tag_class() == .private
	assert prv.tag().tag_number() == 4
	assert prv.payload()! == [u8(3), 4], 'payload ${prv.payload()!.hex()}'
}

fn test_private_element_new_rejects_a_tag_of_another_class() {
	PrivateELement.new(Tag.new(.application, true, 4)!, sample_content) or {
		assert err.msg() == 'Your tag is not private'
		return
	}
	assert false, 'PrivateELement.new with an application tag should have failed'
}

fn test_private_element_from_element_implicit_keeps_the_inner_content() {
	prv := PrivateELement.from_element(Integer.from_int(5), 4, .implicit)!
	assert prv.tag().tag_class() == .private
	assert prv.tag().tag_number() == 4
	assert !prv.tag().is_constructed()
	assert prv.payload()! == integer_five_payload, 'payload ${prv.payload()!.hex()}'
}

// ---------------------------------------------------------------------------
// Tag.universal_tag_type
// ---------------------------------------------------------------------------

fn test_universal_tag_type_maps_the_known_numbers() {
	// Mixed-type arrays are not expressible, so each pair is spelled out.
	assert Tag.new(.universal, false, 1)!.universal_tag_type()! == .boolean
	assert Tag.new(.universal, false, 2)!.universal_tag_type()! == .integer
	assert Tag.new(.universal, false, 5)!.universal_tag_type()! == .null
	assert Tag.new(.universal, false, 10)!.universal_tag_type()! == .enumerated
	assert Tag.new(.universal, false, 12)!.universal_tag_type()! == .utf8string
	assert Tag.new(.universal, true, 16)!.universal_tag_type()! == .sequence
	assert Tag.new(.universal, true, 17)!.universal_tag_type()! == .set
	assert Tag.new(.universal, false, 22)!.universal_tag_type()! == .ia5string
	assert Tag.new(.universal, false, 26)!.universal_tag_type()! == .visiblestring
	assert Tag.new(.universal, false, 27)!.universal_tag_type()! == .generalstring
}

fn test_universal_tag_type_rejects_other_classes_and_reserved_numbers() {
	private_tag := Tag.new(.private, false, 5)!
	if _ := private_tag.universal_tag_type() {
		assert false, 'universal_tag_type on a private tag should have failed'
	} else {
		assert err.msg() == 'Not universal class type'
	}

	// 15 sits inside the reserved gap of the universal table.
	reserved := Tag.new(.universal, false, 15)!
	reserved.universal_tag_type() or {
		assert err.msg() == 'reserved or unknonw number'
		return
	}
	assert false, 'universal_tag_type on tag 15 should have failed'
}

// ---------------------------------------------------------------------------
// Size limits
// ---------------------------------------------------------------------------

fn test_sequence_set_size_accepts_and_rejects() {
	mut seq := Sequence.new()!
	seq.set_size(4)!
	assert seq.size == 4, 'sequence size ${seq.size}'

	seq.set_size(0) or {
		assert err.msg() == 'provides with correct limit'
		return
	}
	assert false, 'Sequence.set_size(0) should have failed'
}

fn test_set_set_size_accepts_and_rejects() {
	mut set := Set.new()!
	set.set_size(4)!
	assert set.size == 4, 'set size ${set.size}'

	set.set_size(-1) or {
		assert err.msg() == 'provides the correct size'
		return
	}
	assert false, 'Set.set_size(-1) should have failed'
}

// ---------------------------------------------------------------------------
// SEQUENCE OF conversions
// ---------------------------------------------------------------------------

fn test_is_sequence_of_checks_every_field() {
	seq := Sequence.from_list([Element(Integer.from_int(5)), Element(Integer.from_int(6))])!
	assert seq.is_sequence_of[Integer]()
	assert !seq.is_sequence_of[Null]()

	// An empty field list vacuously satisfies the check.
	empty := Sequence.new()!
	assert empty.is_sequence_of[Integer]()
}

fn test_into_sequence_of_preserves_matching_and_empty_sequences() ! {
	seq := Sequence.from_list([Element(Integer.from_int(5)), Element(Integer.from_int(6))])!
	converted := seq.into_sequence_of[Integer]()!
	assert converted.fields().len == 2
	assert converted.fields()[0].as_i64()! == 5
	assert converted.fields()[1].as_i64()! == 6
	empty := Sequence.new()!
	assert empty.into_sequence_of[Integer]()!.fields().len == 0
}

fn test_into_sequence_of_rejects_mixed_sequences() ! {
	seq := Sequence.from_list([Element(Integer.from_int(5)), Element(Boolean.new(true))])!
	if _ := seq.into_sequence_of[Integer]() {
		assert false, 'accepted a non-integer field'
	} else {
		assert err.msg() == 'This sequence is not SequenceOf[T]'
	}
}

// ---------------------------------------------------------------------------
// RawElement inner_element
// ---------------------------------------------------------------------------

fn test_raw_element_inner_element_round_trips_an_implicit_wrapper() {
	el := Integer.from_int(5)
	raw := RawElement.from_element(el, .context_specific, 5, .implicit)!
	inner := raw.inner_element()!
	assert inner.equal(el)
	assert raw.payload()! == integer_five_payload, 'content ${raw.payload()!.hex()}'
}

fn test_raw_element_inner_element_round_trips_an_explicit_wrapper() {
	el := Integer.from_int(5)
	raw := RawElement.from_element(el, .context_specific, 5, .explicit)!
	inner := raw.inner_element()!
	assert inner.equal(el)
	assert raw.payload()! == [u8(0x02), 0x01, 0x05], 'content ${raw.payload()!.hex()}'
}

fn test_raw_element_inner_element_requires_a_tag_and_a_non_universal_class() {
	plain := RawElement.new(Tag.new(.private, false, 3)!, sample_content)!
	assert plain.inner_tag() == none
	if _ := plain.inner_element() {
		assert false, 'inner_element without an inner_tag should have failed'
	} else {
		assert err.msg() == 'You dont set an inner_tag'
	}

	universal := RawElement.new(Tag.new(.universal, false, 2)!, sample_content)!
	universal.inner_element() or {
		assert err.msg() == 'inner element from universal class is not availables'
		return
	}
	assert false, 'inner_element on a universal element should have failed'
}

fn test_raw_element_new_rejects_a_constructed_universal_tag_that_is_not_a_sequence() {
	if _ := RawElement.new(Tag.new(.universal, true, 4)!, sample_content) {
		assert false, 'RawElement.new with a constructed universal OCTET STRING tag should have failed'
	} else {
		assert err.msg() == 'unexpected_tag_value required sequence or set number'
	}

	// The same number in primitive form is accepted as a plain raw element.
	RawElement.new(Tag.new(.universal, false, 4)!, sample_content) or {
		assert false, 'RawElement.new with a primitive universal tag failed: ${err.msg()}'
		return
	}
}

fn test_utctime_from_time_rejects_unrepresentable_years() {
	for year in [1949, 2050] {
		t := time.new(year: year, month: 6, day: 1)
		if value := UtcTime.from_time(t) {
			assert false, 'encoded ${year} as ${value.value}'
		}
	}
}
