// Copyright (c) 2022, 2024 blackshirt. All rights reserved.
// Use of this source code is governed by a MIT License
// that can be found in the LICENSE file.
module asn1

import os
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
		BSTest{'abc'.bytes(), 8, BitString{}, error('BitString: bad pad bits or zero length')},
		BSTest{''.bytes(), 2, BitString{}, error('BitString: bad pad bits or zero length')},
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
	]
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
		BSParse{[u8(0x03), 0x01, 0x00], ''.bytes(), 0, none},
		BSParse{[u8(0x03), 0x02, 0x07, 0x00], [u8(0)], 7, none},
		BSParse{[u8(0x03), 0x02, 0x07, 0x80], [u8(0x80)], 7, none},
		BSParse{[u8(0x03), 0x03, 0x04, 0x81, 0xf0], [u8(0x81), 0xf0], 4, none},
		BSParse{[u8(0x03), 0x00], ''.bytes(), 0, error('BitString: zero length bit string')},
		// bad length
		BSParse{[u8(0x03), 0x02, 0x07, 0x01], [u8(0x81)], 0, error('BitString: bad args')},
		// bad args
		BSParse{[u8(0x03), 0x02, 0x07, 0x40], [u8(0x81)], 0, error('BitString: bad args')},
		// bad args
		BSParse{[u8(0x03), 0x02, 0x08, 0x00], [u8(0x81)], 0, error('BitString: bad pad bits or zero length')},
		// bad args
	]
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
]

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
	]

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
		IA5StringTest{'abc', '\x16\x03abc'.bytes(), none},
		IA5StringTest{`🚀`.str(), []u8{}, error('IA5String: contains non-ascii chars')},
		IA5StringTest{')', '\x16\x01)'.bytes(), none},
		IA5StringTest{'\x13\x03ab\x00', []u8{}, error('IA5String: contains non-ascii chars')},
	]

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
	]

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
		UTF8StringTest{'abc', '\x0c\x03abc'.bytes(), none},
		// rocket := `🚀` was rune, single unicode, rocket.bytes() = [240, 159, 154, 128]
		UTF8StringTest{`🚀`.str(), [u8(12), 4, 240, 159, 154, 128], none},
		UTF8StringTest{')', '\x0c\x01)'.bytes(), none},
		UTF8StringTest{'\x13\x03ab\x00', [u8(12), 5, 19, 3, 97, 98, 0], none},
		UTF8StringTest{'Test User 1', '\x0c\x0bTest User 1'.bytes(), none},
		// invalid utf8 string, emoji with removed first and fifth byte
		UTF8StringTest{'🐶🐶🐶🚀'.substr(0, 5), []u8{}, error('Utf8String: invalid UTF-8 string')},
	]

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

struct NumericalTest {
	inp            string
	exp_length     int
	exp_bytelength []u8
	exp_values     []u8
	exp_out        []u8
	err            IError
}

fn test_encode_decode_numericstring_advanced() ! {
	// maps string to repeat
	m := {
		'1': 1
		'2': 10
		'3': 128
		'4': 256
		'5': 65536 // its too long to repeat
		//'6': 16777215
	}
	mut exp := []NumericalTest{}
	for k, v in m {
		s := k.repeat(v) // strings.repeat_string(k, v)
		b := s.bytes()
		ln := Length.new(b.len)!
		mut dst := []u8{}
		ln.encode(mut dst)!

		d := NumericalTest{
			inp:            s
			exp_length:     dst.len
			exp_bytelength: dst
			exp_values:     b
			err:            none
		}

		exp << d
	}

	for c in exp {
		mut exp_out := [u8(TagType.numericstring)]
		exp_out << c.exp_bytelength
		exp_out << c.exp_values
		ns := NumericString.new(c.inp) or {
			assert err == c.err
			continue
		}
		out := encode(ns)!
		assert out == exp_out

		// decode back
		back, _ := NumericString.decode(out)!

		assert back.value == c.inp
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
	]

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
