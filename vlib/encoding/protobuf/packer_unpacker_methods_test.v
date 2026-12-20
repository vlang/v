module protobuf

// extra_wire views a static string fixture as the bytes a test compares with.
fn extra_wire(expected string) []u8 {
	return unsafe { expected.str.vbytes(expected.len) }
}

fn test_packer_writes_uint64_and_enum() {
	mut p := new_packer(EncodeOpts{ initial_cap: 5 })
	p.write_uint64(1, 300)
	p.write_enum(2, 5)
	assert p.bytes() == extra_wire('\x08\xac\x02\x10\x05')
}

fn test_packer_writes_packed_sint64s_and_bools() {
	mut p := new_packer(EncodeOpts{ initial_cap: 8 })
	// -1 zigzags to 1, 1 zigzags to 2.
	p.write_packed_sint64s(1, [i64(-1), 1])
	p.write_packed_bools(2, [true, false])
	assert p.bytes() == extra_wire('\x0a\x02\x01\x02\x12\x02\x01\x00')
}

fn test_packer_writes_packed_fixed64s() {
	mut p := new_packer(EncodeOpts{ initial_cap: 18 })
	p.write_packed_fixed64s(3, [u64(1), 0x0102030405060708])
	assert p.bytes() == extra_wire('\x1a\x10\x01\x00\x00\x00\x00\x00\x00\x00\x08\x07\x06\x05\x04\x03\x02\x01')
}

fn test_unpacker_seek_and_read_methods() {
	mut p := new_packer()
	p.write_uint64(1, 0xdeadbeef)
	p.write_enum(2, -3)
	data := p.bytes().clone()
	mut u := new_unpacker(data, DecodeOpts{})
	start := u.offset()
	number, wire_type := u.read_tag()!
	assert number == 1
	assert wire_type == .varint
	assert u.read_uint64()! == 0xdeadbeef
	// seek hands the tag back for a second read.
	u.seek(start)
	assert u.offset() == start
	again, again_type := u.read_tag()!
	assert again == 1
	assert again_type == .varint
	assert u.read_uint64()! == 0xdeadbeef
	enum_number, enum_type := u.read_tag()!
	assert enum_number == 2
	assert enum_type == .varint
	assert u.read_enum()! == -3
}

fn test_check_wire_type_accepts_matching_and_rejects_mismatch() {
	check_wire_type(1, .varint, .varint) or { panic(err) }
	if _ := check_wire_type(1, .fixed32, .varint) {
		assert false, 'a mismatch must be reported'
	} else {
		assert err is WireTypeMismatchError
		assert err.msg().contains('field 1')
	}
}
