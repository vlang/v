module protobuf

const invalid_utf8_payload = '\xff\xfe'
const invalid_utf8_field_wire = '\x0a\x02\xff\xfe'
const packed_small_varints_wire = '\x0a\x03\x01\x02\x03'

fn packer_fixture_bytes(data string) []u8 {
	// Test assertions only read this view of the static wire fixture.
	return unsafe { data.str.vbytes(data.len) }
}

fn test_new_packer_starts_empty() {
	p := new_packer(EncodeOpts{})
	assert p.len() == 0
	assert p.bytes().len == 0
}

fn test_packer_writes_tag_and_value() {
	mut p := new_packer(EncodeOpts{ initial_cap: 3 })
	p.write_uint32(1, 150)
	// field 1, wire type 0 -> tag 0x08; 150 -> 0x96 0x01
	assert p.bytes() == [u8(0x08), u8(0x96), u8(0x01)]
	assert p.len() == 3
}

fn test_packer_len_delimited() {
	mut p := new_packer(EncodeOpts{ initial_cap: 4 })
	p.write_string(2, 'hi')!
	// field 2, wire type 2 -> tag 0x12; length 2; 'h' 'i'
	assert p.bytes() == packer_fixture_bytes('\x12\x02hi')
}

fn test_packer_writes_default_values_too() {
	// A Packer is a plain writer. It emits what it is told to, including
	// proto3 defaults; the presence rules live in the generated code.
	mut p := new_packer(EncodeOpts{ initial_cap: 2 })
	p.write_bool(1, false)
	assert p.bytes() == packer_fixture_bytes('\x08\x00')

	p.reset()
	p.write_uint32(1, 0)
	assert p.bytes() == packer_fixture_bytes('\x08\x00')
}

fn test_packer_negative_int32_takes_ten_bytes() {
	mut p := new_packer(EncodeOpts{ initial_cap: 11 })
	p.write_int32(1, -1)
	// tag plus the sign-extended 64-bit varint
	assert p.len() == 11
	data := p.bytes()
	assert data[0] == 0x08
	for i in 1 .. 10 {
		assert data[i] == 0xff, 'byte ${i} of the sign extension'
	}
	assert data[10] == 0x01
}

fn test_packer_sint32_negative_is_one_byte() {
	mut p := new_packer(EncodeOpts{ initial_cap: 2 })
	p.write_sint32(1, -1)
	assert p.bytes() == [u8(0x08), u8(0x01)]
}

fn test_packer_fixed_widths() {
	mut p := new_packer(EncodeOpts{ initial_cap: 9 })
	p.write_fixed32(1, 0x01020304)
	// tag 0x0d for field 1 wire type 5, then little-endian
	assert p.bytes() == packer_fixture_bytes('\x0d\x04\x03\x02\x01')

	p.reset()
	p.write_fixed64(1, 0x0102030405060708)
	assert p.bytes() == packer_fixture_bytes('\x09\x08\x07\x06\x05\x04\x03\x02\x01')
}

fn test_packer_floats() {
	mut p := new_packer(EncodeOpts{ initial_cap: 9 })
	p.write_float(1, f32(1.0))
	assert p.bytes() == packer_fixture_bytes('\x0d\x00\x00\x80\x3f')

	p.reset()
	p.write_double(1, f64(1.0))
	assert p.bytes() == packer_fixture_bytes('\x09\x00\x00\x00\x00\x00\x00\xf0\x3f')
}

fn test_packer_reset_keeps_capacity() {
	mut p := new_packer(EncodeOpts{ initial_cap: 64 })
	p.write_string(1, 'hello')!
	assert p.len() == 7
	cap_before := p.bytes().cap
	p.reset()
	assert p.len() == 0
	assert p.bytes().cap == cap_before, 'reset kept the allocation'
	// and the packer is usable again
	p.write_uint32(1, 1)
	assert p.bytes() == [u8(0x08), u8(0x01)]
}

fn test_packer_reserve_grows_once() {
	mut p := new_packer(EncodeOpts{ initial_cap: 4 })
	p.reserve(1000)
	assert p.bytes().cap >= 1000
	assert p.len() == 0, 'reserve must not change the length'
}

const packer_existing_data = [u8(0xaa), 0xbb]!

fn test_packer_from_existing_bytes() {
	// new_packer_from copies the bytes into its own buffer.
	data := unsafe { (&packer_existing_data[0]).vbytes(packer_existing_data.len) }
	mut p := new_packer_from(data, EncodeOpts{ initial_cap: 4 })
	p.write_uint32(1, 1)
	assert p.bytes() == packer_fixture_bytes('\xaa\xbb\x08\x01')
}

fn test_packer_write_string_rejects_bad_utf8_when_asked() {
	bad := invalid_utf8_payload

	mut strict := new_packer(EncodeOpts{ initial_cap: 8, validate_utf8: true })
	if _ := strict.write_string(1, bad) {
		assert false, 'expected invalid UTF-8 to be rejected'
	} else {
		assert err is InvalidUtf8Error
	}
	assert strict.len() == 0, 'a rejected string must not leave a partial field'

	// without the option the same bytes go through untouched
	mut lax := new_packer(EncodeOpts{ initial_cap: 4 })
	lax.write_string(1, bad)!
	assert lax.bytes() == packer_fixture_bytes(invalid_utf8_field_wire)

	// The strict writer still accepts valid multi-byte UTF-8.
	strict.write_string(1, 'héllo')!
	assert strict.len() == 1 + 1 + 6
}

const invalid_utf8_bytes = [u8(0xff), 0xfe]!

fn test_packer_write_bytes_is_exempt_from_utf8() {
	// `bytes` carries arbitrary octets by design, so validation must not
	// apply to it even when the option is on.
	mut p := new_packer(EncodeOpts{ initial_cap: 4, validate_utf8: true })
	// The writer only reads from this fixed two-byte buffer.
	data := unsafe { (&invalid_utf8_bytes[0]).vbytes(invalid_utf8_bytes.len) }
	p.write_bytes(1, data)
	assert p.bytes() == packer_fixture_bytes(invalid_utf8_field_wire)
}

fn test_packer_packed_varints() {
	mut p := new_packer(EncodeOpts{ initial_cap: 5 })
	p.write_packed_varints(1, [u64(1), 2, 3])
	// one tag, one length, then the values
	assert p.bytes() == packer_fixture_bytes(packed_small_varints_wire)
}

fn test_packer_packed_empty_still_writes_a_header() {
	// A present-but-empty list and an absent field are different on the wire,
	// so the empty case still emits the tag and a zero length.
	mut p := new_packer(EncodeOpts{ initial_cap: 2 })
	p.write_packed_varints(1, []u64{})
	assert p.bytes() == [u8(0x0a), u8(0x00)]
}

fn test_packer_packed_sint32s() {
	mut p := new_packer(EncodeOpts{ initial_cap: 5 })
	p.write_packed_sint32s(1, [-1, 1, -2])
	// zigzag: -1 -> 1, 1 -> 2, -2 -> 3
	assert p.bytes() == packer_fixture_bytes(packed_small_varints_wire)
}

fn test_packer_packed_fixed_and_float() {
	mut p := new_packer(EncodeOpts{ initial_cap: 10 })
	p.write_packed_fixed32s(1, [u32(1), 2])
	// two 32-bit values, little-endian
	assert p.bytes() == packer_fixture_bytes('\x0a\x08\x01\x00\x00\x00\x02\x00\x00\x00')

	p.reset()
	p.write_packed_floats(1, [f32(1.0)])
	assert p.bytes() == packer_fixture_bytes('\x0a\x04\x00\x00\x80\x3f')

	p.reset()
	p.write_packed_doubles(1, [f64(1.0)])
	assert p.bytes() == packer_fixture_bytes('\x0a\x08\x00\x00\x00\x00\x00\x00\xf0\x3f')
}

fn test_packer_many_fields_concatenate() {
	mut p := new_packer(EncodeOpts{ initial_cap: 8 })
	p.write_string(1, 'ab')!
	p.write_uint32(2, 3)
	p.write_bool(3, true)
	out := p.bytes()
	assert out == [
		u8(0x0a),
		u8(0x02),
		u8(0x61),
		u8(0x62),
		u8(0x10),
		u8(0x03),
		u8(0x18),
		u8(0x01),
	]
}
