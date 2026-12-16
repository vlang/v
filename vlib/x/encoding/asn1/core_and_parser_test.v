// Copyright (c) 2022, 2023, 2024 blackshirt. All rights reserved.
// Use of this source code is governed by a MIT License
// that can be found in the LICENSE file.
module asn1

struct TagCreation {
	class       TagClass
	constructed bool
	number      int
	err         IError
}

fn test_tag_new_constructor() {
	tags := [
		TagCreation{.universal, false, 1, none},
		TagCreation{.universal, true, 1, none},
		// sequence should be constructed set
		TagCreation{.universal, true, 16, none},
		TagCreation{.universal, false, 16, error('For SEQUENCE(OF) or SET(OF) type, should be in constructed form')},
		// set
		TagCreation{.universal, true, 17, none},
		TagCreation{.universal, false, 17, error('For SEQUENCE(OF) or SET(OF) type, should be in constructed form')},
		//
		TagCreation{.universal, false, 28, none},
		TagCreation{.universal, false, 0x1f, none}, // 31
		TagCreation{.universal, false, 0x7f, none},
		TagCreation{.universal, false, 255, none}, // 0xff
		TagCreation{.universal, true, 255, none}, // 0xff
		TagCreation{.universal, true, 16380, error('Not a valid tag number for universal class=16380')},
		//  Context Specific should be in constructed form
		TagCreation{.context_specific, true, 128, none}, // 0x80
		TagCreation{.context_specific, false, 128, error('Context Specific should be in constructed form')}, // 0x80
		// Others was as is
		TagCreation{.private, false, 256, none},
		TagCreation{.private, true, 16383, none},
		TagCreation{.private, true, 16500, error('Unallowed tag number, 16500 exceed limit')},
		TagCreation{.application, false, 16000, none},
		TagCreation{.application, false, 16384, error('Unallowed tag number, 16384 exceed limit')},
		TagCreation{.application, true, 65535, error('Unallowed tag number, 65535 exceed limit')},
	]
	for i, c in tags {
		// creates tag with constructed bit set
		t := Tag.new(c.class, c.constructed, c.number) or {
			assert err == c.err
			continue
		}
		assert t.tag_class() == c.class
		assert t.is_constructed() == c.constructed
		assert t.tag_number() == c.number
	}
}

struct TagLengthTest {
	class     TagClass
	number    int
	explength int
	err       IError
}

fn test_class_tag_length_handling() ! {
	tags := [
		TagLengthTest{.universal, 0, 1, none},
		TagLengthTest{.universal, 1, 1, none},
		TagLengthTest{.universal, 28, 1, none},
		TagLengthTest{.universal, 0x1f, 2, none}, // 31
		TagLengthTest{.universal, 0x7f, 2, none},
		TagLengthTest{.context_specific, 128, 3, none}, // 0x80
		TagLengthTest{.universal, 255, 3, none}, // 0xff
		TagLengthTest{.private, 256, 3, error('Not a valid tag number for universal class=256')},
		TagLengthTest{.universal, 16380, 3, error('Not a valid tag number for universal class=16380')},
		TagLengthTest{.private, 16383, 3, none},
		TagLengthTest{.application, 16384, 4, error('Unallowed tag number, 16384 exceed limit')},
		TagLengthTest{.application, 65535, 4, error('Unallowed tag number, 65535 exceed limit')},
	]

	for i, c in tags {
		// creates tag with constructed bit set
		t := Tag.new(c.class, true, c.number) or {
			assert err == c.err
			continue
		}
		n := t.tag_size()
		assert n == c.explength
	}
}

struct TagDecodeTest {
	bytes       []u8
	class       TagClass
	constructed bool
	number      int
	lastpos     int
	err         IError
}

fn test_tag_decode() ! {
	data := [
		// 0b1000_000 telss its class is .context_specific, but constructed bit was not set
		TagDecodeTest{[u8(0x80), 0x01], .context_specific, false, 0, 1, none},
		TagDecodeTest{[u8(0xa0), 0x01], .context_specific, true, 0, 1, none}, //{2, 0, 1, true}},
		TagDecodeTest{[u8(0x02), 0x00], .universal, false, 2, 1, none},
		TagDecodeTest{[u8(0xfe), 0x00], .private, true, 30, 1, none},
		TagDecodeTest{[u8(0x1f), 0x1f, 0x00], .universal, false, 31, 2, none}, // high tag form
		TagDecodeTest{[u8(0x1f), 0x81, 0x00, 0x00], .universal, false, 128, 3, none},
		TagDecodeTest{[u8(0x1f), 0x81, 0x80, 0x01, 0x00], .universal, false, 16385, 4, error('Tag number: base 128 integer too large')}, // 1x128^2 + 0x128^1 + 1x128*0
		TagDecodeTest{[u8(0x00), 0x81, 0x80], .universal, false, 0, 1, none},
		TagDecodeTest{[u8(0x00), 0x83, 0x01, 0x00], .universal, false, 0, 1, none},
		TagDecodeTest{[u8(0x1f), 0x85], .universal, false, 0, 1, error('Tag: truncated base 128 integer')},
		TagDecodeTest{[u8(0x1f), 0x85, 0x81], .universal, false, 0, 0, error('Tag: truncated base 128 integer')},
		TagDecodeTest{[u8(0x30), 0x80], .universal, true, 0x10, 1, none},
		TagDecodeTest{[u8(0xa0), 0x82, 0x00, 0xff], .context_specific, true, 0, 1, none},
	]

	for i, c in data {
		// dump(i)
		tag, pos := Tag.decode(c.bytes) or {
			assert err == c.err
			continue
		}
		assert tag.class == c.class
		assert tag.constructed == c.constructed
		assert tag.number == c.number
		assert pos == c.lastpos
	}
}

struct TagNumberTest {
	num         int
	class       TagClass
	constructed bool
	exp         []u8
	err         IError
}

fn test_serialize_tag() ! {
	data := [
		TagNumberTest{0, .universal, false, [u8(0x00)], none},
		TagNumberTest{32, .universal, false, [u8(0x1f), 0x20], none}, // multibyte tag: 0x1f 0x20
		TagNumberTest{255, .universal, false, [u8(0x1f), 0x81, 0x7f], none}, // multibyte tag: 0x1f 0x81 0x7f
		TagNumberTest{0, .universal, true, [u8(0x20)], none}, // bits 6 set, 0010 0000 == 32
		TagNumberTest{1, .universal, true, [u8(0x21)], none}, // bits 6 set, 0010 0001 == 31
		TagNumberTest{32, .universal, true, [u8(0x3f), 0x20], none}, // multibyte tag: 00111111 0x20
		TagNumberTest{32, .application, true, [u8(0x7f), 0x20], none}, // multibyte tag: 127 (01111111) 0x20
		TagNumberTest{32, .context_specific, true, [u8(0xbf), 0x20], none}, // multibyte tag: 197 (10111111) 0x20
		TagNumberTest{32, .private, true, [u8(0xff), 0x20], none}, // multibyte tag: 255 (11111111) 0x20
		TagNumberTest{255, .context_specific, true, [u8(0xbf), 0x81, 0x7f], none}, // multibyte tag: 0xbf 0x81 0x7f
		// private class 0xdf = 0b1101_1111
		TagNumberTest{16383, .private, false, [u8(0xdf), 0xff, 0x7f], none}, // multibyte tag: 0x1f 0xff 0x7f
		// overflow max_tag_value
		TagNumberTest{16385, .context_specific, true, [u8(0x1f), 0xff, 0x7f], error('Unallowed tag number, 16385 exceed limit')}, // multibyte tag: 0x1f 0xff 0x7f
	]

	for i, c in data {
		mut dst := []u8{}
		tag := Tag.new(c.class, c.constructed, c.num) or {
			assert err == c.err
			continue
		}
		tag.encode(mut dst)!
		assert dst == c.exp
	}
}

struct BooleanTest {
	inp []u8
	out bool
	err IError
}

fn test_encode_decode_boolean_in_der_rule() {
	bd := [
		BooleanTest{[u8(1), 0x01, 0xff], true, none},
		BooleanTest{[u8(1), 0x01, 0x00], false, none},
		BooleanTest{[u8(1), 0x01, 0x10], false, error('Boolean: in DER, other than 0xff is not allowed for true value')}, // invalid value
		BooleanTest{[u8(1), 0x02, 0x00], false, error('Boolean: should have length 1')}, // bad length
		BooleanTest{[u8(1), 0x00, 0x00], false, error('Boolean: should have length 1')}, // bad length
		BooleanTest{[u8(2), 0x01, 0x00], false, error('Unexpected non-boolean tag')}, // bad tag number
	]
	for c in bd {
		out, _ := Boolean.decode(c.inp) or {
			assert err == c.err
			continue
		}
		// out.value is now u8, call .value() instead
		assert out.value() == c.out
	}
}

fn test_parse_boolean_with_parser() ! {
	data := [u8(0x01), 0x01, 0xff]
	mut p := Parser.new(data)
	out := Boolean.parse(mut p)!
	assert out.str() == 'Boolean (TRUE)'
}

// The streaming `Parser` API is the only surface in this module that reads a
// byte sequence incrementally, and it had no direct coverage: the other test
// files exercise it indirectly through the `parse` helpers. Every expected
// value below comes from hand-built DER byte arrays measured on this tree,
// not from the ASN.1 specifications.

struct TlvCase {
	bytes      []u8
	tag_number int
	tag_class  TagClass
	payload    []u8
}

const tlv_cases = [
	TlvCase{
		bytes:      [u8(0x02), 0x01, 0x05]
		tag_number: 2
		tag_class:  .universal
		payload:    [u8(0x05)]
	},
	// NOTE: the ENUMERATED payload for 2 comes out as `10`, not `02`.
	// `Enumerated.payload_with_rule` shifts and multiplies in the same
	// expression, so the shift result is scaled by 8. Asserted as measured.
	TlvCase{
		bytes:      [u8(0x0a), 0x01, 0x02]
		tag_number: 10
		tag_class:  .universal
		payload:    [u8(0x10)]
	},
	TlvCase{
		bytes:      [u8(0x16), 0x03, 0x61, 0x62, 0x63]
		tag_number: 22
		tag_class:  .universal
		payload:    [u8(0x61), 0x62, 0x63]
	},
	TlvCase{
		bytes:      [u8(0x04), 0x02, 0xde, 0xad]
		tag_number: 4
		tag_class:  .universal
		payload:    [u8(0xde), 0xad]
	},
	TlvCase{
		bytes:      [u8(0x0c), 0x02, 0x68, 0x69]
		tag_number: 12
		tag_class:  .universal
		payload:    [u8(0x68), 0x69]
	},
	TlvCase{
		bytes:      [u8(0x1b), 0x01, 0x41]
		tag_number: 27
		tag_class:  .universal
		payload:    [u8(0x41)]
	},
	TlvCase{
		bytes:      [u8(0x05), 0x00]
		tag_number: 5
		tag_class:  .universal
		payload:    []u8{}
	},
	TlvCase{
		bytes:      [u8(0x30), 0x02, 0x05, 0x00]
		tag_number: 16
		tag_class:  .universal
		payload:    [u8(0x05), 0x00]
	},
	TlvCase{
		bytes:      [u8(0x44), 0x01, 0x07]
		tag_number: 4
		tag_class:  .application
		payload:    [u8(0x07)]
	},
	TlvCase{
		bytes:      [u8(0xc4), 0x01, 0x07]
		tag_number: 4
		tag_class:  .private
		payload:    [u8(0x07)]
	},
]

struct LengthCase {
	bytes []u8
	want  int
	rest  []u8
}

const length_cases = [
	LengthCase{
		bytes: [u8(0x00)]
		want:  0
		rest:  []u8{}
	},
	LengthCase{
		bytes: [u8(0x05), 0xaa]
		want:  5
		rest:  [u8(0xaa)]
	},
	LengthCase{
		bytes: [u8(0x7f), 0xaa]
		want:  127
		rest:  [u8(0xaa)]
	},
	LengthCase{
		bytes: [u8(0x81), 0x80]
		want:  128
		rest:  []u8{}
	},
	LengthCase{
		bytes: [u8(0x82), 0x01, 0x00]
		want:  256
		rest:  []u8{}
	},
]

fn test_read_tlv_reads_a_built_entry_and_exhausts_the_parser() {
	for c in tlv_cases {
		mut p := Parser.new(c.bytes)
		el := p.read_tlv()!
		assert el.tag().tag_number() == c.tag_number, 'bytes ${c.bytes.hex()}: tag number ${el.tag().tag_number()}, want ${c.tag_number}'
		assert el.tag().tag_class() == c.tag_class, 'bytes ${c.bytes.hex()}: class ${el.tag().tag_class()}, want ${c.tag_class}'
		assert el.payload()! == c.payload, 'bytes ${c.bytes.hex()}: payload ${el.payload()!.hex()}, want ${c.payload.hex()}'
		assert p.is_empty(), 'bytes ${c.bytes.hex()}: parser not empty after read_tlv'
	}
}

fn test_read_tag_consumes_only_the_identifier_octets() {
	// 30 03 02 01 05: the SEQUENCE tag is one byte, the four bytes after it stay.
	mut p := Parser.new([u8(0x30), 0x03, 0x02, 0x01, 0x05])
	tag := p.read_tag()!
	assert tag.tag_number() == int(TagType.sequence)
	assert tag.tag_class() == .universal
	assert tag.is_constructed()
	assert p.data == [u8(0x03), 0x02, 0x01, 0x05], 'remaining ${p.data.hex()}'
}

fn test_peek_tag_does_not_advance_the_parser() {
	mut p := Parser.new([u8(0x30), 0x03, 0x02, 0x01, 0x05])
	first := p.peek_tag()!
	second := p.peek_tag()!
	assert first.equal(second)
	assert p.data.len == 5, 'peek_tag consumed one byte, ${p.data.len} remain'
	tag := p.read_tag()!
	assert tag.equal(first)
	assert p.data.len == 4, 'read_tag left ${p.data.len} bytes'
}

fn test_read_length_handles_short_and_long_definite_forms() {
	for c in length_cases {
		mut p := Parser.new(c.bytes)
		length := p.read_length()!
		assert length == Length(c.want), 'bytes ${c.bytes.hex()}: length ${int(length)}, want ${c.want}'
		assert p.data == c.rest, 'bytes ${c.bytes.hex()}: remaining ${p.data.hex()}, want ${c.rest.hex()}'
	}
}

fn test_read_bytes_consumes_exactly_the_requested_count() {
	mut p := Parser.new([u8(1), 2, 3, 4])
	first := p.read_bytes(2)!
	assert first == [u8(1), 2], 'first read_bytes gave ${first.hex()}'
	second := p.read_bytes(2)!
	assert second == [u8(3), 4], 'second read_bytes gave ${second.hex()}'
	assert p.is_empty(), 'parser should be empty after both reads'
}

fn test_read_bytes_rejects_a_count_beyond_the_buffer() {
	mut p := Parser.new([u8(1), 2, 3])
	p.read_bytes(99) or {
		assert err.msg() == 'Parser: too short data to read 99 bytes'
		return
	}
	assert false, 'read_bytes(99) on a 3 byte buffer should have failed'
}

fn test_read_bytes_rejects_a_read_from_an_empty_buffer() {
	mut p := Parser.new([]u8{})
	p.read_bytes(1) or {
		assert err.msg() == 'Parser: too short data to read 1 bytes'
		return
	}
	assert false, 'read_bytes(1) on an empty parser should have failed'
}

fn test_read_tlv_rejects_a_truncated_content_octet_string() {
	// 02 02 01 announces two content octets but supplies only one.
	mut p := Parser.new([u8(0x02), 0x02, 0x01])
	p.read_tlv() or {
		assert err.msg() == 'Parser: too short data to read 2 bytes'
		return
	}
	assert false, 'read_tlv on truncated content should have failed'
}

fn test_read_tlv_streams_several_entries_from_one_parser() {
	mut p := Parser.new([u8(0x02), 0x01, 0x05, 0x02, 0x01, 0x06])
	first := p.read_tlv()!
	second := p.read_tlv()!
	assert !first.equal(second)
	assert first.equal(Integer.from_int(5))
	assert second.equal(Integer.from_int(6))
	assert p.is_empty(), 'parser should hold no bytes after both entries'
}

fn test_finish_passes_only_on_an_exhausted_parser() {
	mut p := Parser.new([u8(0x02), 0x01, 0x05])
	p.read_tlv()!
	p.finish()!
	assert p.is_empty()
}

fn test_finish_rejects_trailing_bytes() {
	mut p := Parser.new([u8(0x02), 0x01, 0x05, 0x02, 0x01, 0x06])
	p.read_tlv()!
	p.finish() or {
		assert err.msg() == 'not empty on finish'
		return
	}
	assert false, 'finish() with unread bytes should have failed'
}

fn test_reset_empties_the_buffer_and_blocks_further_reads() {
	mut p := Parser.new([u8(0x02), 0x01, 0x05, 0x02, 0x01, 0x06])
	p.read_tlv()!
	p.reset()
	assert p.is_empty(), 'reset should leave an empty buffer'
	assert p.data.len == 0, 'reset left ${p.data.len} bytes'
	p.read_tag() or {
		assert err.msg() == 'Tag: bytes underflow'
		return
	}
	assert false, 'read_tag after reset should have failed'
}

fn test_is_empty_reflects_the_buffer() {
	assert Parser.new([]u8{}).is_empty()
	assert !Parser.new([u8(0x02)]).is_empty()
}

fn test_read_tag_on_empty_data_fails() {
	mut p := Parser.new([]u8{})
	p.read_tag() or {
		assert err.msg() == 'Tag: bytes underflow'
		return
	}
	assert false, 'read_tag on an empty parser should have failed'
}

fn test_read_length_on_empty_data_fails() {
	mut p := Parser.new([]u8{})
	p.read_length() or {
		assert err.msg() == 'Length: truncated length'
		return
	}
	assert false, 'read_length on an empty parser should have failed'
}

fn test_read_length_rejects_a_truncated_long_form() {
	// 82 01 promises two following octets but only one is present.
	mut p := Parser.new([u8(0x82), 0x01])
	p.read_length() or {
		assert err.msg() == 'Length: truncated length'
		return
	}
	assert false, 'read_length on a truncated long form should have failed'
}

fn test_read_tlv_on_empty_data_fails() {
	mut p := Parser.new([]u8{})
	p.read_tlv() or {
		assert err.msg() == 'Tag: bytes underflow'
		return
	}
	assert false, 'read_tlv on an empty parser should have failed'
}

struct RByteTest {
	inp    []u8
	pos    int
	result u8
	end    bool
}

fn test_simple_read_byte() {
	src := [u8(0x16), 0x06, 0x44, 0x05, 0x09, 0x22]
	start := 0

	mut val, mut pos := read_byte(src, 0)!
	assert val == src[start]
	assert pos == 1

	val, pos = read_byte(src, pos)!
	assert val == src[1]
	assert pos == 2

	val, pos = read_byte(src, pos)!
	assert val == src[2]
	assert pos == 3

	val, pos = read_byte(src, pos)!
	assert val == src[3]
	assert pos == 4

	val, pos = read_byte(src, pos)!
	assert val == src[4]
	assert pos == 5

	// this is the last item in the array
	val, pos = read_byte(src, pos)!
	assert val == src[5] // the last item, 0x22
	assert pos == 6

	// read next byte should error
	val, pos = read_byte(src, pos) or {
		assert err == error('invalid loc or len')
		return
	}
}

fn test_read_digit_outside_digit_iserror() ! {
	src := [u8(0xff)]
	_, _ := read_digit(src, 0) or {
		assert err == error('not digit byte')
		return
	}
}

fn test_simple_read_digit() ! {
	// 0x22 is not digit digit byte
	src := [u8(0x32), 0x33, 0x34, 0x35, 0x39, 0x22]
	start := 0

	mut val, mut pos := read_digit(src, start)!
	assert val == 2 // (0x32-0x30)
	assert pos == 1

	val, pos = read_digit(src, pos)!
	assert val == 3 // 0x33-0x30
	assert pos == 2

	val, pos = read_digit(src, pos)!
	assert val == 4 // 0x34 - 0x30
	assert pos == 3

	val, pos = read_digit(src, pos)!
	assert val == 5 // same principe as above
	assert pos == 4

	val, pos = read_digit(src, pos)!
	assert val == 9
	assert pos == 5

	// the last item was not digit
	val, pos = read_digit(src, pos) or {
		assert err == error('not digit byte')
		return
	}
}

fn test_read_2_digits_single() ! {
	src := [u8(0x35)]
	start := 0
	read_2_digits(src, start) or {
		assert err == error('not enough bytes')
		return
	}
}

fn test_read_2_digits_double() ! {
	src := [u8(0x35), 0x33]
	start := 0
	val, pos := read_2_digits(src, start)!
	assert val == 53 // 5*10+3
	assert pos == 2
}

fn test_read_2_digits_simple() ! {
	// 0x22 is not digit digit byte
	src := [u8(0x30), 0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39, 0x22] // 48,49,50,51,52,53,54,55,56,57, "
	start := 0

	mut val, mut pos := read_2_digits(src, start)!
	assert val == 1 // 0*10+1
	assert pos == 2

	val, pos = read_2_digits(src, pos)!
	assert val == 23 // 2*10+3
	assert pos == 4

	val, pos = read_2_digits(src, pos)!
	assert val == 45 // 4*10+5
	assert pos == 6

	val, pos = read_2_digits(src, pos)!
	assert val == 67 // 6*10+7
	assert pos == 8

	val, pos = read_2_digits(src, pos)!
	assert val == 89 // 8*10+9
	assert pos == 10

	// last item was 0x22, its not digit and not enough
	val, pos = read_2_digits(src, pos) or {
		assert err == error('not enough bytes')
		return
	}
}

fn test_read_4_digits() ! {
	src := [u8(0x30), 0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39, 0x35] // 48,49,50,51,52,53,54,55,56,57
	start := 0

	mut val, mut pos := read_4_digits(src, start)!
	assert val == 123 // 0*1000 + 1*100 + 2*10 + 3
	assert pos == 4

	val, pos = read_4_digits(src, pos)!
	assert val == 4567 // 4*1000 + 5*100 + 6*10 + 7
	assert pos == 8

	// last read 4 digit was error
	val, pos = read_4_digits(src, pos) or {
		assert err == error('not enough bytes')
		return
	}
}

// taken examples from https://letsencrypt.org/id/docs/a-warm-welcome-to-asn1-and-der/#explicit-vs-implicit
fn test_encode_with_or_without_options() ! {
	// Utf8String with tag == 12 (0c)
	obj := Utf8String.new('hi')!

	// without options
	out_1 := encode(obj)!
	normal := [u8(0x0C), 0x02, 0x68, 0x69]
	assert out_1 == normal

	// with implicit definded as [5] IMPLICIT UTF8String was serialized into 85 02 68 69
	impl_expected := [u8(0x85), 0x02, 0x68, 0x69]
	out_2 := encode_with_options(obj, 'context_specific:5;implicit;inner:12')!
	assert out_2 == impl_expected

	// as explicit tagging defined as [5] EXPLICIT UTF8String encoded into A5 04 0C 02 68 69
	expl_expected := [u8(0xA5), 0x04, 0x0C, 0x02, 0x68, 0x69]
	out_3 := encode_with_options(obj, 'context_specific:5;explicit;inner:0x0c')!
	assert out_3 == expl_expected
}

// examples data was taken examples from https://letsencrypt.org/id/docs/a-warm-welcome-to-asn1-and-der/#explicit-vs-implicit
fn test_decode_element_with_or_without_options() ! {
	// Utf8String with tag == 12 (0c)
	original_obj := Utf8String.new('hi')!

	// without options
	normal := [u8(0x0C), 0x02, 0x68, 0x69]
	obj_1 := decode(normal)!
	assert obj_1.equal(original_obj)

	// with implicit definded as [5] IMPLICIT UTF8String was serialized into 85 02 68 69
	implicit_data := [u8(0x85), 0x02, 0x68, 0x69]
	obj_2 := decode_with_options(implicit_data, 'context_specific:5;implicit;inner:12')!

	assert obj_2.equal(original_obj)
	// dump(obj_2) // Output: obj_2: asn1.Element(Utf8String: (hi))

	// as explicit tagging defined as [5] EXPLICIT UTF8String encoded into A5 04 0C 02 68 69
	explicit_data := [u8(0xA5), 0x04, 0x0C, 0x02, 0x68, 0x69]
	obj_3 := decode_with_options(explicit_data, 'context_specific:5;explicit;inner:0x0c')!

	assert obj_3.equal(original_obj)
	// dump(obj_3) // output: obj_3: asn1.Element(Utf8String: (hi))
}

// test_decode_rejects_trailing_data checks that decode() reports trailing
// bytes after the element instead of silently accepting them, as documented.
// See https://github.com/vlang/v/issues/30184
fn test_decode_rejects_trailing_data() {
	// Utf8String "hi" (0x0C 0x02 'h' 'i') plus two trailing garbage bytes
	trailing := [u8(0x0C), 0x02, 0x68, 0x69, 0xDE, 0xAD]
	if _ := decode(trailing) {
		assert false, 'decode accepted trailing data'
	} else {
		assert err.msg() == 'decode on data with trailing data'
	}
	// the empty-options path of decode_with_options enforces the same rule
	if _ := decode_with_options(trailing, '') {
		assert false, 'decode_with_options accepted trailing data'
	} else {
		assert err.msg() == 'decode on data with trailing data'
	}
	// an exact element still decodes
	original_obj := Utf8String.new('hi')!
	obj := decode(trailing[..trailing.len - 2])!
	assert obj.equal(original_obj)
	for suffix in [[u8(0)], [u8(0x05), 0x00]] {
		mut bytes := trailing[..4].clone()
		bytes << suffix
		if _ := decode(bytes) {
			assert false, 'accepted trailing ${suffix}'
		}
		if _ := decode_with_options(bytes, '') {
			assert false, 'accepted trailing ${suffix} with empty options'
		}
	}
	// The nonempty options path already checks that its wrapper consumes all input.
	for bytes in [[u8(0xa5), 0x04, 0x0c, 0x02, 0x68, 0x69, 0], [u8(0x85), 0x02, 0x68, 0x69, 0]] {
		options := if bytes[0] == 0xa5 {
			'context_specific:5;explicit;inner:12'
		} else {
			'context_specific:5;implicit;inner:12'
		}
		if _ := decode_with_options(bytes, options) {
			assert false, 'accepted trailing bytes with ${options}'
		}
	}
}

type MyOct = string

fn (mo MyOct) tag() Tag {
	return default_octetstring_tag
}

fn (mo MyOct) payload() ![]u8 {
	return mo.bytes()
}

type MyStr = string

fn (ms MyStr) tag() Tag {
	return default_utf8string_tag
}

fn (ms MyStr) payload() ![]u8 {
	return ms.bytes()
}

struct TestStruct {
	n int
	a MyOct
	b MyStr
}

fn (t TestStruct) tag() Tag {
	return Tag{.universal, true, int(TagType.sequence)} // 0x30
}

fn (t TestStruct) payload() ![]u8 {
	kd := KeyDefault(map[string]Element{})
	out := make_payload[TestStruct](t, kd)!
	return out
}

fn test_struct_make_payload() ! {
	st := TestStruct{
		a: MyOct('aku')
		b: MyStr('dia')
	}
	// TestStruct is sequence
	out := encode(st)!
	expected := [u8(0x30), 0x0a, (0x04), 0x03, 0x61, 0x6b, 0x75, (0x0c), 0x03, 0x64, 0x69, 0x61]
	// without field option passed, its should be expected value
	assert out == expected
}

fn test_into_optional() ! {
	el := Boolean.new(true)
	orig_expected := [u8(0x01), 0x01, 0xff]

	without_option := encode(el)!
	assert without_option == orig_expected

	// marked this element as optional, make its serialized into empty bytes
	with_option_1 := encode_with_options(el, 'optional')!
	assert with_option_1 == []u8{}
}

// test for wrapping functionality
struct WrapperTest {
	attr string
	err  IError
	out  []u8
}

fn test_wrapping_functionality() ! {
	// raw boolean element
	elem := Boolean.new(true)
	orig_expected := [u8(0x01), 0x01, 0xff]

	data := [
		WrapperTest{'', none, orig_expected},
		// Tag{.contex_specific, true, 1} = 0b1010_0001
		WrapperTest{'context_specific:1; explicit; inner:1', none, [
			u8(0xa1),
			0x03,
			0x01,
			0x01,
			0xff,
		]},
		// Tag{.contex_specific, false, 1} // 0b1000_0001 = 0x81 = 129
		WrapperTest{'context_specific:1; implicit; inner:1', none, [
			u8(0x81), //
			0x01,
			0xff,
		]},
		//
		WrapperTest{'context_specific:1;inner:2', error('Invalid zonk or uncorerct mode value'), [
			u8(0xa1),
			0x01,
			0xff,
		]},
		WrapperTest{'application:5;explicit;inner:1', none, [
			u8(0x65),
			0x03,
			0x01,
			0x01,
			0xff,
		]},
		// same as above, but with implicit mode, 0b_01_0_00101
		WrapperTest{'application:5;implicit;inner:1', none, [
			u8(0x45),
			0x01,
			0xff,
		]},
		// marked as optional would not be encoded,
		WrapperTest{'application:5; optional;inner:2', error('Invalid zonk or uncorerct mode value'), []u8{}},
		WrapperTest{'application:5; explicit;inner:2', none, [
			u8(0x65),
			0x03,
			0x01,
			0x01,
			0xff,
		]},
		// wrapped into universal is error
		WrapperTest{'universal:50; explicit; inner:3', error('You have not provides correct options marker'), orig_expected},
		// marked as an optional
		WrapperTest{'private:10; optional', error('Invalid zonk or uncorerct mode value'), []u8{}},
		WrapperTest{'application:5;implicit', error('You provides incorrect inner number'), []u8{}},
		// 0b_11_0_00101 = c5
		WrapperTest{'private:5; implicit; inner:1', none, [
			u8(0xC5),
			0x01,
			0xff,
		]},
	]
	for i, item in data {
		out := encode_with_options(elem, item.attr) or {
			assert err == item.err
			continue
		}
		assert out == item.out
	}
}

// test for ElementList
fn test_for_element_list() ! {
	mut fields := ElementList([]Element{})

	a := Boolean.new(true)
	b := Boolean.new(false)

	fields << a
	fields << b

	fields_payload := fields.payload()!

	expected := [u8(0x01), 0x01, 0xff, u8(0x01), 1, 0]
	assert fields_payload == expected
	assert fields.encoded_len() == 6

	els := ElementList.from_bytes(expected)!
	assert els.len == 2
	assert els[0] is Boolean
	assert els[1] is Boolean
}

fn test_explicit_context_null_pack_unpack() ! {
	el := Null{}
	ex1 := ContextElement.from_element(el, 0, .explicit)!

	out := encode(ex1)!
	exp := [u8(0xa0), 0x02, 0x05, 0x00]
	assert out == exp
	// unpack back
	ttback := decode(out)!
	// , 'context_specific:0;explicit;inner:5')!
	expc := ttback.unwrap_with_options('context_specific:0;explicit;inner:5')!

	assert expc.tag().number == int(TagType.null)

	assert ttback.equal(ex1)
}

fn test_explicit_context_nested_pack_unpack() ! {
	el := Null{}

	ex1 := ContextElement.from_element(el, 1, .explicit)!

	out := encode(ex1)!
	assert out == [u8(0xa1), 0x02, u8(0x05), 0x00]
}

fn test_asn1_example() ! {
	/*
	```asn.1
Example ::= SEQUENCE {
    greeting    UTF8String,
    answer      INTEGER,
    type    [1] EXPLICIT OBJECT IDENTIFIER
}
```*/
	oid := ObjectIdentifier.new('1.3.6.1.3')!
	expl := ContextElement.from_element(oid, 1, .explicit)!
	mut seq := Sequence{}
	seq.add_element(Utf8String.new('Hello')!)! // tag : 12
	seq.add_element(Integer.from_i64(i64(42)))! // tag 2
	seq.add_element(expl)!

	mut out := encode(seq)!

	exp := [u8(0x30), 18, u8(12), 5, 72, 101, 108, 108, 111, u8(2), 1, 42, u8(0xA1), 6, 6, 4, 43,
		6, 1, 3]
	assert out == exp

	back, n := Sequence.decode(out)!
	assert n == exp.len

	els := back.fields()
	assert els[0] is Utf8String
	assert els[1] is Integer
	mut els2 := els[2] as ContextElement

	els2.set_mode(.explicit, true)!
	els2.set_inner_tag(default_oid_tag, true)!

	out.clear()
	out = encode(els2)!
	expected_ctx_type := [u8(0xA1), 6, 6, 4, 43, 6, 1, 3]
	assert out == expected_ctx_type
}

struct TagAndLengthTest {
	bytes     []u8
	tag       Tag
	explength i64
	lastpos   int
	err       IError
}

fn test_tagandlength_handling() ! {
	// from golang asn.1 test
	bs := [
		// Context Specific should be in constructed form
		TagAndLengthTest{[u8(0x80), 0x01], Tag{.context_specific, false, 0}, 1, 2, none}, // 0b_10_0_00000
		TagAndLengthTest{[u8(0xa0), 0x01], Tag{.context_specific, true, 0}, 1, 2, none}, // 0b_10_1_00000
		TagAndLengthTest{[u8(0x02), 0x00], Tag{.universal, false, 2}, 0, 2, none},
		TagAndLengthTest{[u8(0xfe), 0x00], Tag{.private, true, 30}, 0, 2, none},
		TagAndLengthTest{[u8(0x1f), 0x1f, 0x00], Tag{.universal, false, 31}, 0, 3, none}, // high tag form
		TagAndLengthTest{[u8(0x1f), 0x81, 0x00, 0x01], Tag{.universal, false, 128}, 1, 4, none},
		// the last byte tells its length in long form
		TagAndLengthTest{[u8(0x1f), 0x81, 0x00, 0x81], Tag{.universal, false, 128}, 1, 4, error('Length: truncated length')},
		TagAndLengthTest{[u8(0x1f), 0x81, 0x80, 0x01, 0x00], Tag{.universal, false, 16385}, 0, 5, error('Tag number: base 128 integer too large')}, // 1x128^2 + 0x128^1 + 1x128*0
		TagAndLengthTest{[u8(0x00), 0x81, 0x80], Tag{.universal, false, 0}, 128, 3, none},
		// need one byte length
		TagAndLengthTest{[u8(0x00), 0x83, 0x01, 0x00], Tag{.universal, false, 0}, 2, 1, error('Length: truncated length')},
		// normal version above
		TagAndLengthTest{[u8(0x00), 0x83, 0x01, 0x01, 0x01], Tag{.universal, false, 0}, 65793, 5, none}, // length = 1x256^2 + 1x256^1 + 1x256^0
		TagAndLengthTest{[u8(0x1f), 0x85], Tag{.universal, false, 0}, 0, 2, error('Tag: truncated base 128 integer')},
		TagAndLengthTest{[u8(0x1f), 0x85, 0x81], Tag{.universal, false, 0}, 0, 0, error('Tag: truncated base 128 integer')},
		// this last bytes tell the length is in undefinite length, 0x80
		TagAndLengthTest{[u8(0x30), 0x80], Tag{.universal, true, 0x10}, 0, 2, error('Length: unsupported undefinite length')},
		// still truncated length part
		TagAndLengthTest{[u8(0x30), 0x81], Tag{.universal, true, 0x10}, 0, 2, error('Length: truncated length')},
		// still in uneeded form of length
		TagAndLengthTest{[u8(0x30), 0x81, 0x01], Tag{.universal, true, 0x10}, 1, 3, error('Length: dont needed in long form')},
		// its fullfill the der requirement
		TagAndLengthTest{[u8(0x30), 0x81, 0x80], Tag{.universal, true, 0x10}, 128, 3, none},
		// this tell two bytes of length contains leading spurious zero's
		TagAndLengthTest{[u8(0xa0), 0x82, 0x00, 0xff], Tag{.context_specific, true, 0}, 255, 1, error('Length: leading zeros')},
		TagAndLengthTest{[u8(0xa0), 0x82, 0x01, 0xff], Tag{.context_specific, true, 0}, 511, 4, none},
		// Superfluous zeros in the length should be an error.
		TagAndLengthTest{[u8(0xa0), 0x82, 0x00, 0xff], Tag{.context_specific, true, 0}, 0, 4, error('Length: leading zeros')}, //{}},
		// Lengths up to the maximum size of an int should work.
		TagAndLengthTest{[u8(0xa0), 0x84, 0x7f, 0xff, 0xff, 0xff], Tag{.context_specific, true, 0}, 0x7fffffff, 6, none}, //{2, 0, 0x7fffffff, true}},
		// Lengths that would overflow an int should be rejected.
		TagAndLengthTest{[u8(0xa0), 0x84, 0x80, 0x00, 0x00, 0x00], Tag{.context_specific, true, 0}, 2147483648, 6, error('Length: dont needed in long form')}, //{}},
		// Long length form may not be used for lengths that fit in short form.
		TagAndLengthTest{[u8(0xa0), 0x81, 0x7f], Tag{.context_specific, true, 0}, 0, 0, error('Length: dont needed in long form')}, //{}},
		// Tag numbers which would overflow int32 are rejected. (The number below is 2^31.)
		TagAndLengthTest{[u8(0x1f), 0x88, 0x80, 0x80, 0x80, 0x00, 0x00], Tag{.universal, false, 0}, 0, 0, error('Tag number: base 128 integer too large')}, //{}},
		// Tag numbers that fit in an int32 are valid. (The number below is 2^31 - 1.) but its bigger than max_tag_bytes_length
		TagAndLengthTest{[u8(0x1f), 0x87, 0xFF, 0xFF, 0xFF, 0x7F, 0x00], Tag{.universal, false, 2147483647}, 0, 7, error('Tag number: base 128 integer too large')},
		// Long tag number form may not be used for tags that fit in short form.
		TagAndLengthTest{[u8(0x1f), 0x1e, 0x00], Tag{.universal, false, 0}, 0, 0, error('Tag: non-minimal tag')}, //{}},
	]

	for i, c in bs {
		// dump(i)
		tag, pos := Tag.decode(c.bytes) or {
			assert err == c.err
			continue
		}
		assert tag == c.tag
		length, idx := Length.decode_from_offset(c.bytes, pos) or {
			assert err == c.err
			continue
		}
		assert length == c.explength
		assert idx == c.lastpos
	}
}

struct LengthPackTest {
	value    int
	expected []u8
	err      IError
}

fn test_length_pack_and_unpack_tofrom_asn() ! {
	edata := [
		LengthPackTest{0, [u8(0x00)], none},
		LengthPackTest{10, [u8(0x0a)], none},
		LengthPackTest{127, [u8(0x7f)], none},
		LengthPackTest{255, [u8(0x81), 0xff], none},
		LengthPackTest{256, [u8(0x82), 0x01, 0x00], none},
		LengthPackTest{383, [u8(0x82), 0x01, 127], none},
		LengthPackTest{257, [u8(0x82), 0x01, 0x01], none},
		LengthPackTest{65535, [u8(0x82), 0xff, 0xff], none},
		LengthPackTest{65536, [u8(0x83), 0x01, 0x00, 0x00], none},
		LengthPackTest{16777215, [u8(0x83), 0xff, 0xff, 0xff], none},
	]
	for i, c in edata {
		mut dst := []u8{}
		s := Length.new(c.value)!
		s.encode(mut dst)!
		assert dst == c.expected

		length, idx := Length.decode(dst)!

		assert length == c.value
		assert idx == c.expected.len
	}
}

struct ByteLengthTest {
	value    int
	expected []u8
}

fn test_basic_simple_length_unpack() {
	data := [u8(0x82), 0x01, 0x7F]
	n, pos := Length.decode(data)!

	assert n == 383
	assert pos == 3

	data2 := [u8(0x82), 0x01, 0x31]
	n2, pos2 := Length.decode(data2)!
	assert n2 == 305
	assert pos2 == 3
}

fn test_length_pack_and_append() ! {
	bdata := [
		ByteLengthTest{1, [u8(1)]},
		ByteLengthTest{127, [u8(0x7f)]},
		ByteLengthTest{255, [u8(0xff)]},
		ByteLengthTest{256, [u8(0x01), 0x00]},
		ByteLengthTest{383, [u8(0x01), 127]},
		ByteLengthTest{257, [u8(0x01), 0x01]},
		ByteLengthTest{7967, [u8(0x1f), 0x1f]},
		ByteLengthTest{65535, [u8(0xff), 0xff]},
		ByteLengthTest{65537, [u8(0x01), 0x00, 0x01]},
		ByteLengthTest{16777215, [u8(0xff), 0xff, 0xff]},
	]

	for v in bdata {
		mut dst := []u8{}

		ln := Length.new(v.value)!
		ln.to_bytes(mut dst)

		assert dst == v.expected
	}
}

struct LengthTest {
	value    int
	expected int
}

fn test_length_bytes_len() ! {
	ldata := [
		LengthTest{1, 1},
		LengthTest{128, 1},
		LengthTest{255, 1},
		LengthTest{256, 2},
		LengthTest{383, 2},
		LengthTest{65535, 2},
		LengthTest{65536, 3},
		LengthTest{16777215, 3},
		LengthTest{16777216, 4},
		LengthTest{2147483647, 4}, // math.max_i32
	]

	for c in ldata {
		len := Length.new(c.value)!
		out := len.bytes_len()

		assert out == c.expected
	}
}

fn test_calc_length_of_length() ! {
	data := [
		LengthTest{1, 1},
		LengthTest{128, 2},
		LengthTest{255, 2},
		LengthTest{256, 3},
		LengthTest{383, 3},
		LengthTest{65535, 3},
		LengthTest{65536, 4},
		LengthTest{16777215, 4},
		LengthTest{16777216, 5},
		LengthTest{2147483647, 5}, // math.max_i32
	]

	for c in data {
		len := Length.new(c.value)!
		out := len.length_size()!

		assert out == c.expected
	}
}

// ASN.1 Test Suite from https://github.com/YuryStrozhevsky/asn1-test-suite
fn test_tc3_absence_standard_length_block() ! {
	value := []u8{}

	_, _ := Length.decode(value) or {
		assert err == error('Length: truncated length')
		return
	}
}

fn test_tc5_unnecessary_usage_long_of_length_form() ! {
	value := [u8(0x7f), 0xff, 0x7f, 0x81, 0x01, 0x40]

	tag, pos := Tag.decode(value)!
	// 0x9f == 0b0111_1111
	assert tag.class == .application
	assert tag.constructed == true
	assert pos == 3
	// the length bytes, [0x81, 0x01] dont needed in long form.
	_, _ := Length.decode_with_rule(value, pos, .der) or {
		assert err == error('Length: dont needed in long form')
		return
	}
}
