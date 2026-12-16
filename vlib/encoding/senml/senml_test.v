module senml

import math

fn test_json_golden() ! {
	p := Pack{
		base_name: 'sensors/'
		records:   [
			Record{
				name:  'temp'
				unit:  'Cel'
				value: 21.5
			},
			Record{
				name:  'hum'
				unit:  '%RH'
				value: 40.0
			},
		]
	}
	assert p.encode_json()! == '[{"bn":"sensors/","n":"temp","u":"Cel","v":21.5},{"n":"hum","u":"%RH","v":40.0}]'
}

fn sample_pack() Pack {
	return Pack{
		base_time:    1_700_000_000
		base_unit:    'Cel'
		base_version: 10
		records:      [
			Record{
				name:        'dev/temp'
				time:        1.5
				update_time: 2.5
				value:       -3.25
			},
			Record{
				name:         'dev/label'
				time:         3
				string_value: 'boiler'
			},
			Record{
				name:       'dev/on'
				bool_value: true
			},
			Record{
				name:       'dev/blob'
				data_value: [u8(0), 1, 2, 255]
			},
			Record{
				name: 'dev/energy'
				sum:  12.5
			},
		]
	}
}

fn test_json_roundtrip() ! {
	original := sample_pack()
	decoded := decode_json(original.encode_json()!)!
	assert decoded.base_time == original.base_time
	assert decoded.base_unit == original.base_unit
	assert decoded.base_version == original.base_version
	assert decoded.records.len == original.records.len
	assert decoded.records[0].name == 'dev/temp'
	assert decoded.records[0].time == 1.5
	assert decoded.records[0].update_time == 2.5
	assert decoded.records[0].value or { 0 } == -3.25
	assert decoded.records[1].string_value or { '' } == 'boiler'
	assert decoded.records[2].bool_value or { false }
	assert decoded.records[3].data_value or { [] } == [u8(0), 1, 2, 255]
	assert decoded.records[4].sum or { 0 } == 12.5
}

fn test_json_data_value_is_base64() ! {
	p := Pack{
		records: [
			Record{
				data_value: [u8(0), 1, 2, 255]
			},
		]
	}
	assert p.encode_json()! == '[{"vd":"AAEC_w"}]'
}

fn test_cbor_roundtrip() ! {
	original := sample_pack()
	bytes := original.encode_cbor()!
	decoded := decode_cbor(bytes)!
	assert decoded.base_time == original.base_time
	assert decoded.base_unit == original.base_unit
	assert decoded.base_version == original.base_version
	assert decoded.records.len == original.records.len
	assert decoded.records[0].value or { 0 } == -3.25
	assert decoded.records[1].string_value or { '' } == 'boiler'
	assert decoded.records[2].bool_value or { false }
	assert decoded.records[3].data_value or { [] } == [u8(0), 1, 2, 255]
	assert decoded.records[4].sum or { 0 } == 12.5
}

fn test_empty_pack() ! {
	assert Pack{}.encode_json()! == '[]'
	assert decode_json('[]')!.records.len == 0
	assert decode_cbor(Pack{}.encode_cbor()!)!.records.len == 0
}

fn test_non_finite_is_rejected() {
	bad := Pack{
		records: [
			Record{
				value: math.inf(1)
			},
		]
	}
	if _ := bad.encode_json() {
		assert false, 'infinity was encoded'
	}
	bad_nan := Pack{
		records: [
			Record{
				value: math.nan()
			},
		]
	}
	if _ := bad_nan.encode_json() {
		assert false, 'NaN was encoded'
	}
}

fn test_json_extension_fields() ! {
	assert decode_json('[{"zz":1,"v":1}]')!.records.len == 1
	if _ := decode_json('[{"zz_":1}]') {
		assert false, 'unknown mandatory field was accepted'
	}
}

fn test_json_rejects_wrong_value_type() {
	if _ := decode_json('[{"v":"text"}]') {
		assert false, 'string value field was accepted'
	}
	if _ := decode_json('[{"n":1}]') {
		assert false, 'numeric name was accepted'
	}
}

fn test_cbor_rejects_non_array() {
	// CBOR integer 1.
	if _ := decode_cbor([u8(0x01)]) {
		assert false, 'scalar CBOR was accepted'
	}
}

fn test_invalid_json() {
	if _ := decode_json('not json') {
		assert false, 'invalid JSON was accepted'
	}
}

fn test_cbor_standard_labels() ! {
	// [{-2: "a", 2: 1}]
	wire := [u8(0x81), 0xa2, 0x21, 0x61, 0x61, 0x02, 0x01]
	p := decode_cbor(wire)!
	assert p.base_name == 'a'
	assert p.records[0].value or { 0 } == 1
	assert p.encode_cbor()! == wire
}

fn test_json_rejects_unsupported_inputs() {
	for text in ['[{"vd":"AAEC/w=="}]', '[{"bver":11,"v":1}]', '[{"bn":"a","v":1},{"bn":"b","v":2}]'] {
		if _ := decode_json(text) {
			assert false, text
		}
	}
}

fn test_invalid_record_value_counts() {
	for record in [Record{ name: 'empty' }, Record{ value: 0.0, bool_value: false },
		Record{ string_value: '', data_value: []u8{}, sum: 0.0 }] {
		p := Pack{ records: [record] }
		if _ := p.encode_json() {
			assert false, 'invalid JSON record encoded'
		}
		if _ := p.encode_cbor() {
			assert false, 'invalid CBOR record encoded'
		}
	}
	for text in ['[{"n":"empty"}]', '[{"v":0,"vb":false}]', '[{"vs":"","vd":"","s":0}]'] {
		if _ := decode_json(text) {
			assert false, text
		}
	}
	// [{}], [{2: 0, 4: false}], [{3: "", 8: h'', 5: 0}]
	for wire in [[u8(0x81), 0xa0], [u8(0x81), 0xa2, 2, 0, 4, 0xf4],
		[u8(0x81), 0xa3, 3, 0x60, 8, 0x40, 5, 0]] {
		if _ := decode_cbor(wire) {
			assert false, 'invalid CBOR record decoded'
		}
	}
}

fn test_sum_with_and_without_value() ! {
	p := Pack{ records: [Record{ name: 'a', sum: 0.0 }, Record{ name: 'b', sum: 1.0, value: 0.0 }] }
	for pack in [decode_json(p.encode_json()!)!, decode_cbor(p.encode_cbor()!)!] {
		assert pack.records[0].sum or { -1.0 } == 0.0
		assert pack.records[0].value == none
		assert pack.records[1].value or { -1.0 } == 0.0
		assert pack.records[1].sum or { -1.0 } == 1.0
	}
}
