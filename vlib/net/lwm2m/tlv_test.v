module lwm2m

import time

fn tlv_entry(typ TlvType, id u16, value []u8) TlvEntry {
	return TlvEntry{
		typ:   typ
		id:    id
		value: value
	}
}

fn decode_fails(data []u8) bool {
	_ := decode_tlv(data) or { return true }
	return false
}

fn integer_decode_fails(data []u8) bool {
	_ := i64_from_bytes(data) or { return true }
	return false
}

fn value_to_bytes_fails(value ResourceValue) bool {
	_ := value_to_bytes(value) or { return true }
	return false
}

fn value_from_bytes_fails(data []u8, hint ResourceValue) bool {
	_ := value_from_bytes(data, hint) or { return true }
	return false
}

fn value_to_text_fails(value ResourceValue) bool {
	_ := value_to_text(value) or { return true }
	return false
}

fn text_to_value_fails(text string, hint ResourceValue) bool {
	_ := text_to_value(text, hint) or { return true }
	return false
}

fn test_encode_resource_with_value_golden() {
	assert encode_tlv([tlv_entry(.resource_with_value, 0, [u8(1)])]) == [u8(0xC1), 0x00, 0x01]
}

fn test_encode_object_instance_golden() {
	instance := TlvEntry{
		typ:      .object_instance
		id:       0
		children: [tlv_entry(.resource_with_value, 0, [u8(1)])]
	}
	assert encode_tlv([instance]) == [u8(0x03), 0x00, 0xC1, 0x00, 0x01]
}

fn test_encode_16_bit_id_golden() {
	assert encode_tlv([tlv_entry(.resource_with_value, 0x0102, [u8(0xaa)])]) == [
		u8(0xE1),
		0x01,
		0x02,
		0xaa,
	]
}

fn test_encode_extended_length_golden() {
	// A length of 8 needs the one byte extension.
	assert encode_tlv([tlv_entry(.resource_with_value, 5, 'abcdefgh'.bytes())]) == [
		u8(0xC8),
		0x05,
		0x08,
		`a`,
		`b`,
		`c`,
		`d`,
		`e`,
		`f`,
		`g`,
		`h`,
	]
}

fn test_encode_long_length() {
	value := []u8{len: 300, init: index}
	encoded := encode_tlv([tlv_entry(.resource_with_value, 1, value)])
	// Two length extension bytes, 300 = 0x012c, in bits 4-3 of the header.
	assert encoded[0] == 0xD0
	assert encoded[1] == 0x01
	assert encoded[2] == 0x01
	assert encoded[3] == 0x2c
	assert encoded.len == 4 + 300
	decoded := decode_tlv(encoded) or { panic(err) }
	assert decoded.len == 1
	assert decoded[0].value == value
}

fn test_encode_multiple_resource_golden() {
	multiple := TlvEntry{
		typ:      .multiple_resource
		id:       1
		children: [tlv_entry(.resource_instance, 0, [u8(1)]),
			tlv_entry(.resource_instance, 1, [u8(2)])]
	}
	assert encode_tlv([multiple]) == [u8(0x86), 0x01, 0x41, 0x00, 0x01, 0x41, 0x01, 0x02]
}

fn test_decode_golden() {
	decoded := decode_tlv([u8(0x03), 0x00, 0xC1, 0x00, 0x01]) or { panic(err) }
	assert decoded.len == 1
	assert decoded[0].typ == .object_instance
	assert decoded[0].id == 0
	assert decoded[0].children.len == 1
	assert decoded[0].children[0].typ == .resource_with_value
	assert decoded[0].children[0].id == 0
	assert decoded[0].children[0].value == [u8(1)]
}

fn test_decode_16_bit_id() {
	decoded := decode_tlv([u8(0xE1), 0x01, 0x02, 0xaa]) or { panic(err) }
	assert decoded[0].id == 0x0102
	assert decoded[0].value == [u8(0xaa)]
}

fn test_decode_extended_lengths() {
	// One length extension byte: length 8.
	mut one := [u8(0xC8), 0x01, 0x08]
	one << [u8(7)].repeat(8)
	assert (decode_tlv(one) or { panic(err) })[0].value.len == 8
	// Two length extension bytes: length 256.
	mut two := [u8(0xD0), 0x01, 0x01, 0x00]
	two << [u8(7)].repeat(256)
	assert (decode_tlv(two) or { panic(err) })[0].value.len == 256
	// Three length extension bytes: length 65536.
	mut three := [u8(0xD8), 0x01, 0x01, 0x00, 0x00]
	three << [u8(7)].repeat(65536)
	assert (decode_tlv(three) or { panic(err) })[0].value.len == 65536
}

fn test_roundtrip_nested() {
	entries := [
		TlvEntry{
			typ:      .object_instance
			id:       0
			children: [
				tlv_entry(.resource_with_value, 0, [u8(21)]),
				TlvEntry{
					typ:      .multiple_resource
					id:       6
					children: [tlv_entry(.resource_instance, 0, [u8(1)]),
						tlv_entry(.resource_instance, 1, [u8(5)])]
				},
				tlv_entry(.resource_with_value, 0x0102, 'long value'.bytes()),
			]
		},
	]
	encoded := encode_tlv(entries)
	decoded := decode_tlv(encoded) or { panic(err) }
	assert decoded.len == 1
	assert decoded[0].children.len == 3
	assert decoded[0].children[1].typ == .multiple_resource
	assert decoded[0].children[1].children.len == 2
	assert decoded[0].children[2].id == 0x0102
	// Re-encoding the decoded entries reproduces the payload byte for byte.
	assert encode_tlv(decoded) == encoded
}

fn test_decode_rejects_truncated() {
	// Object instance header promising three bytes with only two present.
	assert decode_fails([u8(0x03), 0x00, 0xC1, 0x00])
	// Missing the length extension byte.
	assert decode_fails([u8(0xC8), 0x01])
	// Missing the second length extension byte.
	assert decode_fails([u8(0xD0), 0x01, 0x01])
	// Missing the third length extension byte.
	assert decode_fails([u8(0xD8), 0x01, 0x01, 0x00])
	// Missing id.
	assert decode_fails([u8(0xC1)])
	// Missing value.
	assert decode_fails([u8(0xC1), 0x01])
	// A nested entry that is itself truncated.
	assert decode_fails([u8(0x02), 0x00, 0xC1])
}

fn test_decode_empty() {
	assert (decode_tlv([]u8{}) or { panic(err) }).len == 0
}

fn test_integer_bytes() {
	assert i64_bytes(0) == [u8(0)]
	assert i64_bytes(127) == [u8(0x7f)]
	assert i64_bytes(-1) == [u8(0xff)]
	assert i64_bytes(128) == [u8(0x00), 0x80]
	assert i64_bytes(-129) == [u8(0xff), 0x7f]
	assert i64_bytes(32768) == [u8(0x00), 0x00, 0x80, 0x00]
	assert i64_bytes(2147483648) == [u8(0x00), 0x00, 0x00, 0x00, 0x80, 0x00, 0x00, 0x00]
	values := [i64(0), 1, -1, 127, 128, -128, -129, 32767, 32768, -32769, 2147483647, 2147483648,
		-2147483649, 9223372036854775807, -9223372036854775808]
	for value in values {
		assert i64_from_bytes(i64_bytes(value)) or { panic(err) } == value
	}
	assert i64_from_bytes([u8(0xff), 0xff]) or { panic(err) } == -1
}

fn test_integer_rejects_bad_length() {
	assert integer_decode_fails([u8(1), 2, 3])
	assert integer_decode_fails([]u8{})
}

fn test_value_bytes_roundtrip() {
	values := [
		ResourceValue(true),
		ResourceValue(false),
		ResourceValue(i64(-42)),
		ResourceValue(f32(2.5)),
		ResourceValue(f64(1.0 / 3)),
		ResourceValue(ObjLink{
			object_id:   3
			instance_id: 1
		}),
		ResourceValue('hello'),
		ResourceValue(time.unix(1700000000)),
		ResourceValue([u8(0xde), 0xad, 0xbe, 0xef]),
	]
	for value in values {
		bytes := value_to_bytes(value) or { panic(err) }
		back := value_from_bytes(bytes, value) or { panic(err) }
		assert value_equal(back, value), '${value_type_name(value)} bytes roundtrip'
	}
}

fn test_value_bytes_golden() {
	assert value_to_bytes(ResourceValue(true)) or { panic(err) } == [u8(1)]
	assert value_to_bytes(ResourceValue(i64(1))) or { panic(err) } == [u8(1)]
	assert value_to_bytes(ResourceValue('abc')) or { panic(err) } == 'abc'.bytes()
	assert value_to_bytes(ResourceValue(ObjLink{
		object_id:   3
		instance_id: 0
	})) or { panic(err) } == [u8(0), 3, 0, 0]
	assert value_to_bytes(ResourceValue(time.unix(0x0102))) or { panic(err) } == [
		u8(1),
		2,
	]
}

fn test_value_from_bytes_rejects_bad_length() {
	assert value_from_bytes_fails([u8(1), 2], ResourceValue(f32(0)))
	assert value_from_bytes_fails([u8(1)], ResourceValue(f64(0)))
	assert value_from_bytes_fails([u8(1), 2], ResourceValue(ObjLink{}))
	assert value_from_bytes_fails([u8(1), 2], ResourceValue(bool(false)))
}

fn test_value_text_roundtrip() {
	values := [
		ResourceValue(true),
		ResourceValue(false),
		ResourceValue(i64(-42)),
		ResourceValue(f64(2.5)),
		ResourceValue(ObjLink{
			object_id:   3
			instance_id: 0
		}),
		ResourceValue('hello world'),
		ResourceValue(time.unix(1700000000)),
		ResourceValue([u8(0xde), 0xad, 0xbe, 0xef]),
	]
	for value in values {
		text := value_to_text(value) or { panic(err) }
		back := text_to_value(text, value) or { panic(err) }
		assert value_equal(back, value), '${value_type_name(value)} text roundtrip'
	}
}

fn test_value_text_golden() {
	assert value_to_text(ResourceValue(true)) or { panic(err) } == '1'
	assert value_to_text(ResourceValue(false)) or { panic(err) } == '0'
	assert value_to_text(ResourceValue(i64(42))) or { panic(err) } == '42'
	assert value_to_text(ResourceValue('tcp')) or { panic(err) } == 'tcp'
	assert value_to_text(ResourceValue(ObjLink{
		object_id:   3
		instance_id: 1
	})) or { panic(err) } == '3:1'
	assert value_to_text(ResourceValue(time.unix(100))) or { panic(err) } == '100'
}

fn test_value_text_rejects_bad_input() {
	assert text_to_value_fails('2', ResourceValue(true))
	assert text_to_value_fails('x', ResourceValue(i64(0)))
	assert text_to_value_fails('3', ResourceValue(ObjLink{}))
	assert text_to_value_fails('3:0:1', ResourceValue(ObjLink{}))
}

fn test_multiple_resource_has_no_single_value() {
	multiple := ResourceValue(MultiResource{
		instances: [ResourceInstance{
			id:    0
			value: ResourceValue(i64(1))
		}]
	})
	assert value_to_bytes_fails(multiple)
	assert value_to_text_fails(multiple)
	assert value_from_bytes_fails([u8(1)], multiple)
}

fn test_value_equal_and_type_name() {
	assert value_equal(ResourceValue(i64(1)), ResourceValue(i64(1)))
	assert !value_equal(ResourceValue(i64(1)), ResourceValue(i64(2)))
	assert !value_equal(ResourceValue(i64(1)), ResourceValue('1'))
	assert value_equal(ResourceValue(time.unix(5)), ResourceValue(time.unix(5)))
	assert !value_equal(ResourceValue(time.unix(5)), ResourceValue(time.unix(6)))
	assert value_equal(ResourceValue(MultiResource{
		instances: [ResourceInstance{
			id:    0
			value: ResourceValue(i64(1))
		}]
	}), ResourceValue(MultiResource{
		instances: [ResourceInstance{
			id:    0
			value: ResourceValue(i64(1))
		}]
	}))
	assert value_type_name(ResourceValue(i64(0))) == 'integer'
	assert value_type_name(ResourceValue([]u8{})) == 'opaque'
}
