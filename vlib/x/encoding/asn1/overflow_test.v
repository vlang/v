// Copyright (c) 2022, 2024 blackshirt. All rights reserved.
// Use of this source code is governed by a MIT License
// that can be found in the LICENSE file.
module asn1

// W9-6: long-form DER lengths must accumulate without overflowing int.
fn test_length_decode_rejects_oversized_long_form() {
	// 0x86 = 6 length octets; value = 2^32 + 256, which wraps to 256 in 32-bit int.
	src := [u8(0x86), 0x01, 0x00, 0x00, 0x00, 0x01, 0x00]
	$if new_int ?&& x64 {
		// int is 64-bit here, so the exact value is preserved without wrapping.
		length, next := Length.decode(src)!
		assert int(length) == (1 << 40) + 256
		assert next == src.len
	} $else {
		if _, _ := Length.decode(src) {
			assert false, 'oversized long-form length was accepted'
		} else {
			assert err.msg().contains('length exceed limit value'), err.msg()
		}
		// Full 6-byte form with max_int + 1 must also be rejected.
		too_big := [u8(0x86), 0x00, 0x00, 0x00, 0x80, 0x00, 0x00]
		if _, _ := Length.decode(too_big) {
			assert false, 'max_int + 1 length was accepted'
		} else {
			assert err.msg().contains('length exceed limit value'), err.msg()
		}
	}
	// A valid long-form length below the limit still decodes.
	ok := [u8(0x83), 0x01, 0x00, 0x00]
	length, next := Length.decode(ok)!
	assert length == 65536
	assert next == ok.len
}

fn test_parser_rejects_oversized_long_form_tlv() {
	// SEQUENCE with long-form length 2^32 + 256.
	src := [u8(0x30), 0x86, 0x01, 0x00, 0x00, 0x00, 0x01, 0x00]
	mut parser := Parser.new(src)
	$if new_int ?&& x64 {
		// The length fits in 64-bit int, so only the missing payload is reported.
		if _ := parser.read_tlv() {
			assert false, 'truncated TLV was accepted'
		} else {
			assert err.msg().contains('too short data'), err.msg()
		}
	} $else {
		if _ := parser.read_tlv() {
			assert false, 'oversized TLV length was accepted'
		} else {
			assert err.msg().contains('length exceed limit value'), err.msg()
		}
	}
}

// W9-10: tag number decoding must be bounded before shifting.
fn test_tag_decode_rejects_overlong_tag_number() {
	mut src := [u8(0x9f)]
	for _ in 0 .. 10 {
		src << u8(0x81)
	}
	src << u8(0x00)
	if _, _ := Tag.from_bytes(src) {
		assert false, 'overlong tag number was accepted'
	} else {
		assert err.msg().contains('too long') || err.msg().contains('too large'), err.msg()
	}
	// The largest supported tag number (16383) is still accepted.
	valid := [u8(0x9f), 0xff, 0x7f]
	tag, rest := Tag.from_bytes(valid)!
	assert tag.tag_number() == 16383
	assert rest.len == 0
}

// W9-11: base-128 OID arcs must be bounded before shifting.
fn test_base128_decode_rejects_overlong_arc() {
	mut src := []u8{}
	for _ in 0 .. 10 {
		src << u8(0x81)
	}
	src << u8(0x00)
	if _, _ := decode_base128_int(src, 0) {
		assert false, 'overlong base-128 arc was accepted'
	} else {
		assert err.msg().contains('too large') || err.msg().contains('too long'), err.msg()
	}
	// An OID content with an oversized first arc must also be rejected.
	mut oid_src := [u8(0x2a)]
	oid_src << src
	if _ := ObjectIdentifier.from_bytes(oid_src) {
		assert false, 'OID with overlong arc was accepted'
	} else {
		assert err.msg().contains('too large') || err.msg().contains('too long'), err.msg()
	}
	// A normal arc still decodes.
	val, next := decode_base128_int([u8(0x81), 0x00], 0)!
	assert val == 128
	assert next == 2
}
