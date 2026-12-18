module senml

fn test_base_value_and_sum_round_trip() ! {
	p := Pack{
		base_value: 1.5
		base_sum:   2.5
		records:    [
			Record{
				value: 3.5
			},
		]
	}
	text := p.encode_json()!
	assert text == '[{"bv":1.5,"bs":2.5,"v":3.5}]'
	decoded := decode_json(text)!
	assert decoded.base_value or { 0 } == 1.5
	assert decoded.base_sum or { 0 } == 2.5
}

fn test_unit_field_is_decoded() ! {
	p := decode_json('[{"u":"Cel","v":1}]')!
	assert p.records[0].unit == 'Cel'
}

fn test_cbor_encodes_a_negative_integral_value_as_an_int() ! {
	p := Pack{
		records: [
			Record{
				value: -5.0
			},
		]
	}
	wire := p.encode_cbor()!
	// [{-5: ...}] is [0x81, 0xa1, 0x02, 0x24]: map with key 2 ('v') and the
	// major-type-1 integer -5 (0x20 | 4).
	assert wire.bytestr() == '\x81\xa1\x02\x24'
	decoded := decode_cbor(wire)!
	assert decoded.records[0].value or { 0 } == -5.0
}

fn test_cbor_skips_text_and_out_of_range_keys() ! {
	// [{ "x": 1, 2: 1 }]: a text key is ignored and the numeric one is read.
	text_key := decode_cbor([u8(0x81), 0xa2, 0x61, 0x78, 0x01, 0x02, 0x01])!
	assert text_key.records[0].value or { 0 } == 1
	// [{ 9: 1, 2: 1 }]: a numeric key outside -6..8 is ignored.
	out_of_range := decode_cbor([u8(0x81), 0xa2, 0x09, 0x01, 0x02, 0x01])!
	assert out_of_range.records[0].value or { 0 } == 1
}
