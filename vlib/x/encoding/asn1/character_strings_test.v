// Copyright (c) 2022, 2024 blackshirt. All rights reserved.
// Use of this source code is governed by a MIT License
// that can be found in the LICENSE file.
module asn1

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
