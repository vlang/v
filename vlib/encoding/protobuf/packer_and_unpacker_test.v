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
	assert p.bytes() == packer_fixture_bytes('\x08\x96\x01')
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
	assert p.bytes() == packer_fixture_bytes('\x08\x01')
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
	assert p.bytes() == packer_fixture_bytes('\x08\x01')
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
	assert p.bytes() == packer_fixture_bytes('\x0a\x00')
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
	assert out == packer_fixture_bytes('\x0a\x02ab\x10\x03\x18\x01')
}

// The byte views borrow exact-size static fixtures for the readers and assertions.
const unpacker_tag_data = [u8(0x08), 0x96, 0x01]!
const unpacker_tag_bytes = unsafe { (&unpacker_tag_data[0]).vbytes(unpacker_tag_data.len) }

fn test_unpacker_reads_tag() {
	mut u := new_unpacker(unpacker_tag_bytes, DecodeOpts{})
	number, wire_type := u.read_tag()!
	assert number == 1
	assert wire_type == .varint
	assert u.read_uint32()! == 150
	assert u.eof()
	assert u.remaining() == 0
}

const unpacker_offsets_data = [u8(0x08), 0x01, 0x10, 0x02]!
const unpacker_offsets_bytes = unsafe { (&unpacker_offsets_data[0]).vbytes(unpacker_offsets_data.len) }

fn test_unpacker_offset_tracks_reads() {
	mut u := new_unpacker(unpacker_offsets_bytes, DecodeOpts{})
	assert u.offset() == 0
	u.read_tag()!
	assert u.offset() == 1
	u.read_uint32()!
	assert u.offset() == 2
	assert u.remaining() == 2
}

const unpacker_nonzero_bool_data = [u8(0x08), 0x02]!
const unpacker_nonzero_bool_bytes = unsafe { (&unpacker_nonzero_bool_data[0]).vbytes(unpacker_nonzero_bool_data.len) }

fn test_unpacker_bool_round_trip() {
	// proto3 says any non-zero value is true, so a producer that wrote 2
	// instead of 1 still has to decode as true.
	mut p := new_packer(EncodeOpts{ initial_cap: 2 })
	for value in [true, false] {
		p.reset()
		p.write_bool(1, value)
		mut u := new_unpacker(p.bytes(), DecodeOpts{})
		u.read_tag()!
		assert u.read_bool()! == value
	}
	mut u := new_unpacker(unpacker_nonzero_bool_bytes, DecodeOpts{})
	u.read_tag()!
	assert u.read_bool()! == true
}

fn test_unpacker_uint_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 6 })
	p.write_uint32(1, 4294967295)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_uint32()! == 4294967295
}

fn test_unpacker_int32_negative_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 11 })
	p.write_int32(1, -2147483648)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_int32()! == -2147483648
}

fn test_unpacker_int64_negative_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 11 })
	p.write_int64(1, -9223372036854775807 - 1)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_int64()! == -9223372036854775807 - 1
}

fn test_unpacker_sint_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 7 })
	p.write_sint32(1, -12345)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_sint32()! == -12345

	p.reset()
	p.write_sint64(1, -1234567890123)
	mut v := new_unpacker(p.bytes(), DecodeOpts{})
	v.read_tag()!
	assert v.read_sint64()! == -1234567890123
}

fn test_unpacker_fixed_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 14 })
	p.write_fixed32(1, 0xdeadbeef)
	p.write_fixed64(2, 0x0123456789abcdef)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_fixed32()! == 0xdeadbeef
	u.read_tag()!
	assert u.read_fixed64()! == 0x0123456789abcdef
	assert u.eof()
}

fn test_unpacker_sfixed_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 14 })
	p.write_sfixed32(1, -12345)
	p.write_sfixed64(2, -1234567890123)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_sfixed32()! == -12345
	u.read_tag()!
	assert u.read_sfixed64()! == -1234567890123
}

fn test_unpacker_float_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 14 })
	p.write_float(1, f32(3.5))
	p.write_double(2, f64(-2.25))
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_float()! == f32(3.5)
	u.read_tag()!
	assert u.read_double()! == f64(-2.25)
}

const unpacker_byte_payload_data = [u8(0xde), 0xad, 0xbe, 0xef]!
const unpacker_byte_payload_bytes = unsafe { (&unpacker_byte_payload_data[0]).vbytes(unpacker_byte_payload_data.len) }

fn test_unpacker_string_and_bytes() {
	mut p := new_packer(EncodeOpts{ initial_cap: 13 })
	p.write_string(1, 'hello')!
	p.write_bytes(2, unpacker_byte_payload_bytes)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_string()! == 'hello'
	u.read_tag()!
	assert u.read_bytes()! == unpacker_byte_payload_bytes
	assert u.eof()
}

const unpacker_invalid_utf8_data = [u8(0xff), 0xfe]!
const unpacker_invalid_utf8_bytes = unsafe { (&unpacker_invalid_utf8_data[0]).vbytes(unpacker_invalid_utf8_data.len) }

fn test_unpacker_read_string_rejects_bad_utf8_when_asked() {
	mut p := new_packer(EncodeOpts{})
	p.write_bytes(1, unpacker_invalid_utf8_bytes)
	mut strict := new_unpacker(p.bytes(), DecodeOpts{ validate_utf8: true })
	if number, _ := strict.read_tag() {
		if _ := strict.read_string() {
			assert false, 'expected invalid UTF-8 to be rejected at field ${number}'
		} else {
			assert err is InvalidUtf8Error
		}
	} else {
		assert false, 'expected the tag to read cleanly'
	}

	// the same payload is fine when validation is off
	mut lax := new_unpacker(p.bytes(), DecodeOpts{})
	lax.read_tag()!
	assert lax.read_string()! == '\xff\xfe'
}

fn test_unpacker_len_delimited_bounds() {
	// read_len_delimited starts at the length, not at a tag, so these buffers
	// begin with the count.
	// a length that claims more than the buffer holds
	mut overlong := new_unpacker([u8(0x05), u8(0x01)], DecodeOpts{})
	if got := overlong.read_len_delimited() {
		assert false, 'expected an overlong length to fail, got ${got}'
	} else {
		assert err is UnexpectedEofError
	}
}

const unpacker_exact_length_data = [u8(0x02), 0x01, 0x02]!
const unpacker_exact_length_bytes = unsafe { (&unpacker_exact_length_data[0]).vbytes(unpacker_exact_length_data.len) }
const unpacker_pair_data = [u8(0x01), 0x02]!
const unpacker_pair_bytes = unsafe { (&unpacker_pair_data[0]).vbytes(unpacker_pair_data.len) }
const unpacker_zero_length_data = [u8(0x00)]!
const unpacker_zero_length_bytes = unsafe { (&unpacker_zero_length_data[0]).vbytes(unpacker_zero_length_data.len) }

fn test_unpacker_len_delimited_exact_and_zero() {
	// a length of exactly what is left is fine
	mut ok := new_unpacker(unpacker_exact_length_bytes, DecodeOpts{})
	payload := ok.read_len_delimited()!
	assert payload == unpacker_pair_bytes
	// and so is a zero length
	mut zero := new_unpacker(unpacker_zero_length_bytes, DecodeOpts{})
	empty := zero.read_len_delimited()!
	assert empty.len == 0
}

fn test_unpacker_length_ceiling_is_checked_before_the_int_cast() {
	// A length is a 64-bit value while `int` is 32 bits on some targets, so
	// casting first would wrap. This declares u64 max with no payload behind
	// it: nine continuation bytes then the terminator, which is the longest
	// varint a 64-bit value can have.
	mut data := []u8{len: 10, init: 0xff}
	data[9] = 0x01
	mut u := new_unpacker(data, DecodeOpts{})
	if got := u.read_len_delimited() {
		assert false, 'expected the ceiling to reject this, got ${got}'
	} else {
		assert err is MaxLengthError
	}
}

fn test_unpacker_custom_length_ceiling() {
	// a length just past a tightened ceiling
	mut p := new_packer(EncodeOpts{})
	p.write_bytes(1, []u8{len: 16, init: 0xaa})
	// start at the length the packer wrote, which is a full 16
	mut tight := new_unpacker(p.bytes()[1..], DecodeOpts{ max_length: 8 })
	if got := tight.read_len_delimited() {
		assert false, 'expected max_length 8 to reject 16 bytes, got ${got}'
	} else {
		assert err is MaxLengthError
	}
	// and the default ceiling is far above a small message
	mut roomy := new_unpacker(p.bytes()[1..], DecodeOpts{})
	payload := roomy.read_len_delimited()!
	assert payload.len == 16
}

fn test_unpacker_skip_field_steps_over_unknown_fields() {
	// The forward-compatibility requirement: a newer producer's extra field
	// must not break an older consumer.
	mut p := new_packer(EncodeOpts{})
	p.write_uint32(1, 42)
	p.write_string(99, 'a field from the future')!
	p.write_uint32(2, 7)

	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	mut seen := map[int]u64{}
	for !u.eof() {
		number, wire_type := u.read_tag()!
		if number == 1 || number == 2 {
			seen[number] = u.read_uint32()!
		} else {
			u.skip_field(number, wire_type)!
		}
	}
	assert seen[1] == 42
	assert seen[2] == 7
	assert seen.len == 2, 'the unknown field must not be recorded'
	assert u.eof()
}

fn test_unpacker_skip_field_rejects_when_unknown_fields_are_not_allowed() {
	mut p := new_packer(EncodeOpts{})
	p.write_string(99, 'a field from the future')!
	mut u := new_unpacker(p.bytes(), DecodeOpts{ allow_unknown_fields: false })
	number, wire_type := u.read_tag()!
	if _ := u.skip_field(number, wire_type) {
		assert false, 'expected the unknown field to be rejected'
	} else {
		assert err is UnknownFieldError
	}
}

fn test_unpacker_skip_covers_every_fixed_width() {
	mut p := new_packer(EncodeOpts{})
	p.write_uint32(10, 1)
	p.write_sint64(11, -5)
	p.write_fixed32(12, 9)
	p.write_fixed64(13, 9)
	p.write_string(14, 'x')!
	p.write_message(15, unpacker_pair_bytes)

	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	for _ in 0 .. 6 {
		number, wire_type := u.read_tag()!
		u.skip_field(number, wire_type)!
	}
	assert u.eof(), 'skipping every field must land exactly on the end'
}

fn test_unpacker_rejects_group_wire_types() {
	// start_group is tag ...| 3. A group's extent cannot be found without
	// reading fields the reader does not understand, so it is refused.
	for n in [3, 4] {
		data := [u8(0x08 | n), u8(0x01)]!
		// The reader borrows exactly the two bytes of this case.
		bytes := unsafe { (&data[0]).vbytes(data.len) }
		mut u := new_unpacker(bytes, DecodeOpts{})
		number, wire_type := u.read_tag()!
		if _ := u.skip_field(number, wire_type) {
			assert false, 'expected group wire type ${n} to be refused'
		} else {
			assert err is GroupUnsupportedError
		}
	}
}

fn test_unpacker_rejects_unassigned_wire_types() {
	// Six and seven were never assigned, so a tag naming one is malformed
	// rather than merely unknown.
	for n in [6, 7] {
		data := [u8(0x08 | n), u8(0x01)]!
		// The reader borrows exactly the two bytes of this case.
		bytes := unsafe { (&data[0]).vbytes(data.len) }
		mut u := new_unpacker(bytes, DecodeOpts{})
		if got, _ := u.read_tag() {
			assert false, 'expected wire type ${n} to be rejected, got ${got}'
		} else {
			assert err is UnknownWireTypeError
		}
	}
}

fn test_unpacker_rejects_out_of_range_field_number() {
	// Field number zero is reserved: a tag of zero names no field.
	mut u := new_unpacker([u8(0x00), u8(0x01)], DecodeOpts{})
	if got, _ := u.read_tag() {
		assert false, 'expected field number 0 to be rejected, got ${got}'
	} else {
		assert err is MalformedError
	}
}

fn test_unpacker_rejects_a_field_number_that_would_wrap_to_a_legal_one() {
	// 2^32 + 1 is 1 once truncated to 32 bits, so a target with a 32-bit `int`
	// would read it as field 1 unless the range is checked before the cast.
	mut data := []u8{}
	put_varint(mut data, ((u64(1) << 32) | 1) << 3)
	data << u8(0x01)
	mut u := new_unpacker(data, DecodeOpts{})
	if got, _ := u.read_tag() {
		assert false, 'expected field number 2^32+1 to be rejected, got ${got}'
	} else {
		assert err is MalformedError
	}
	// The largest legal number still reads back as itself.
	mut ok := []u8{}
	put_varint(mut ok, field_key(max_field_number, .varint))
	mut v := new_unpacker(ok, DecodeOpts{})
	number, _ := v.read_tag()!
	assert number == max_field_number
}

fn test_unpacker_depth_limit() {
	// Each nesting level costs two bytes, so a 40-byte input can nest 20 deep.
	// Without a bound that is a denial of service rather than a big message.
	mut payload := [u8(0x00)]
	for _ in 0 .. 20 {
		// wrap: field 1, length-delimited, one byte of inner message
		mut wrapped := [u8(0x0a), u8(payload.len)]
		wrapped << payload
		payload = wrapped.clone()
	}
	mut u := new_unpacker(payload, DecodeOpts{ max_depth: 5 })
	for _ in 0 .. 5 {
		u.enter()!
	}
	if _ := u.enter() {
		assert false, 'expected the depth limit to stop the descent'
	} else {
		assert err is MaxDepthError
	}
}

fn test_unpacker_sub_reads_a_nested_message() {
	mut inner := new_packer(EncodeOpts{})
	inner.write_uint32(1, 99)
	mut outer := new_packer(EncodeOpts{})
	outer.write_message(1, inner.bytes())
	outer.write_uint32(2, 5)

	mut u := new_unpacker(outer.bytes(), DecodeOpts{})
	number, wire_type := u.read_tag()!
	assert number == 1
	assert wire_type == .length_delimited
	mut nested := u.sub()!
	inner_number, _ := nested.read_tag()!
	assert inner_number == 1
	assert nested.read_uint32()! == 99
	assert nested.eof()
	// the parent is positioned just past the nested payload
	u.read_tag()!
	assert u.read_uint32()! == 5
	assert u.eof()
}

fn test_unpacker_enter_leave_track_depth() {
	mut u := new_unpacker([]u8{}, DecodeOpts{})
	assert u.depth == 0
	u.enter()!
	u.enter()!
	assert u.depth == 2
	u.leave()
	assert u.depth == 1
	u.leave()
	assert u.depth == 0
	// leaving past zero must not wrap around
	u.leave()
	assert u.depth == 0
}

const unpacker_padded_varint_data = [u8(0x08), 0xac, 0x82, 0x00]!
const unpacker_padded_varint_bytes = unsafe { (&unpacker_padded_varint_data[0]).vbytes(unpacker_padded_varint_data.len) }

fn test_unpacker_nonminimal_varint_accepted_by_default() {
	// 300 padded to three bytes must still read as 300, because the spec asks
	// parsers to accept it.
	mut u := new_unpacker(unpacker_padded_varint_bytes, DecodeOpts{})
	u.read_tag()!
	assert u.read_uint32()! == 300
}

fn test_unpacker_nonminimal_varint_rejected_when_asked() {
	mut u := new_unpacker(unpacker_padded_varint_bytes,
		DecodeOpts{ reject_nonminimal_varint: true })
	u.read_tag()!
	if got := u.read_uint32() {
		assert false, 'expected the padded varint to be rejected, got ${got}'
	} else {
		assert err is MalformedError
	}
}

const unpacker_minimal_varint_data = [u8(0x08), 0xac, 0x02]!
const unpacker_minimal_varint_bytes = unsafe { (&unpacker_minimal_varint_data[0]).vbytes(unpacker_minimal_varint_data.len) }

fn test_unpacker_minimal_varint_passes_strict_mode() {
	mut u := new_unpacker(unpacker_minimal_varint_bytes,
		DecodeOpts{ reject_nonminimal_varint: true })
	u.read_tag()!
	assert u.read_uint32()! == 300
}

fn test_unpacker_truncated_value_fails() {
	// tag says varint, but the varint runs off the end
	data := [u8(0x08), u8(0x80)]!
	// Keep the original two-byte boundary when borrowing the fixture.
	bytes := unsafe { (&data[0]).vbytes(data.len) }
	mut u := new_unpacker(bytes, DecodeOpts{})
	u.read_tag()!
	if got := u.read_uint32() {
		assert false, 'expected a truncated value to fail, got ${got}'
	} else {
		assert err is UnexpectedEofError
	}
}

fn test_unpacker_packed_reads_back() {
	// A packed field is one length-delimited run of values; unpack it by hand
	// the way generated code does.
	mut p := new_packer(EncodeOpts{ initial_cap: 7 })
	p.write_packed_varints(1, [u64(1), 200, 300])
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	number, wire_type := u.read_tag()!
	assert number == 1
	assert wire_type == .length_delimited
	mut values := []u64{cap: 3}
	mut sub := u.sub()!
	for !sub.eof() {
		values << sub.read_varint()!
	}
	assert values == [u64(1), 200, 300]
}
