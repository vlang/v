module utp

// utp_decode_error_msg returns the error text from a decode that must fail,
// or an empty string when decode wrongly succeeds.
fn utp_decode_error_msg(data []u8) string {
	decode(data) or {
		return err.msg()
	}
	return ''
}

// utp_encode_error_msg returns the error text from an encode that must fail,
// or an empty string when encode wrongly succeeds.
fn utp_encode_error_msg(p &Packet) string {
	encode(p) or {
		return err.msg()
	}
	return ''
}

// test_state_header_literal_wire pins every byte of a 20-byte ST_STATE
// header, including big-endian fields and a sequence number at 0xffff.
fn test_state_header_literal_wire() {
	expected := [
		u8(0x21),
		0x00,
		0x12,
		0x34, // type/version, ext kind 0, connection id
		0x01,
		0x02,
		0x03,
		0x04, // timestamp
		0x00,
		0x00,
		0x05,
		0x00, // timestamp_diff
		0x00,
		0x01,
		0x00,
		0x00, // window_size
		0xff,
		0xff,
		0x00,
		0x00, // seq_nr, ack_nr
	]
	mut p := new_state(0x1234, 0xffff, 0, 65536)
	p.timestamp = 0x01020304
	p.timestamp_diff = 0x0500
	wire := encode(&p)!
	assert wire == expected, 'encoded state header: ${wire.hex()}'

	back := decode(expected)!
	assert back.typ == st_state
	assert back.version == version
	assert back.connection_id == 0x1234
	assert back.timestamp == 0x01020304
	assert back.timestamp_diff == 0x0500
	assert back.window_size == 65536
	assert back.seq_nr == 0xffff, 'sequence number must not be sign-extended'
	assert back.ack_nr == 0
	assert back.payload.len == 0
	assert back.extensions.len == 0
}

// test_constructors_set_type_and_fields checks the five packet constructors
// against the type nibble each one must put on the wire.
fn test_constructors_set_type_and_fields() {
	packets := [
		new_syn(0x1234, 1),
		new_state(0x1234, 2, 1, 1024),
		new_data(0x1234, 3, 2, 1024, [u8(1), 2]),
		new_fin(0x1234, 4, 3, 1024),
		new_reset(0x1234, 5),
	]
	types := [st_syn, st_state, st_data, st_fin, st_reset]
	first_bytes := [u8(0x41), 0x21, 0x01, 0x11, 0x31]
	for i, p in packets {
		assert p.version == version
		assert p.connection_id == 0x1234
		assert p.typ == types[i], 'packet ${i} has wrong type'
		mut q := p
		wire := encode(&q)!
		assert wire[0] == first_bytes[i], 'packet ${i} first byte ${wire[0]:02x}'
		back := decode(wire)!
		assert back.typ == p.typ
	}
	assert packets[0].ack_nr == 0
	assert packets[0].window_size == 0
	assert packets[1].seq_nr == 2 && packets[1].ack_nr == 1 && packets[1].window_size == 1024
	assert packets[2].payload == [u8(1), 2]
	assert packets[4].ack_nr == 0 && packets[4].window_size == 0
}

// test_data_packet_with_extensions_wire pins the extension chain encoding,
// where byte 1 and each extension's first byte carry the NEXT kind, with
// zero terminating the chain, and checks a full payload round trip.
fn test_data_packet_with_extensions_wire() {
	mut p := new_data(0xabcd, 0xfffe, 0xfffd, 1400, [u8(0xde), 0xad, 0xbe, 0xef])
	p.timestamp = 0x11223344
	p.timestamp_diff = 500
	e1 := Extension{ kind: 1, data: [u8(1), 2, 3, 4] }
	e2 := Extension{ kind: 2, data: [u8(0xaa)] }
	p.extensions = [e1, e2]

	expected := [
		u8(0x01),
		0x01,
		0xab,
		0xcd, // ST_DATA, first ext kind, connection id
		0x11,
		0x22,
		0x33,
		0x44, // timestamp
		0x00,
		0x00,
		0x01,
		0xf4, // timestamp_diff = 500
		0x00,
		0x00,
		0x05,
		0x78, // window_size = 1400
		0xff,
		0xfe,
		0xff,
		0xfd, // seq_nr, ack_nr near the wrap point
		0x02,
		0x04,
		0x01,
		0x02,
		0x03,
		0x04, // ext 1: next kind, len, data
		0x00,
		0x01,
		0xaa, // ext 2: next kind 0, len, data
		0xde,
		0xad,
		0xbe,
		0xef, // payload
	]
	wire := encode(&p)!
	assert wire == expected, 'encoded data packet: ${wire.hex()}'

	back := decode(expected)!
	assert back.typ == st_data
	assert back.connection_id == 0xabcd
	assert back.timestamp == 0x11223344
	assert back.timestamp_diff == 500
	assert back.window_size == 1400
	assert back.seq_nr == 0xfffe
	assert back.ack_nr == 0xfffd
	assert back.payload == [u8(0xde), 0xad, 0xbe, 0xef]
	assert back.extensions.len == 2, 'expected two extensions'
	assert back.extensions[0].kind == 1
	assert back.extensions[0].data == [u8(1), 2, 3, 4]
	assert back.extensions[1].kind == 2
	assert back.extensions[1].data == [u8(0xaa)]
}

// test_packet_round_trips checks that every field, including an empty
// extension list and 32-bit field values above 24 bits, survives a round trip.
fn test_packet_round_trips() {
	mut p := new_data(0xbeef, 0x0001, 0x0000, 0x0010_0000, [u8(0x00), 0xff, 0x7f])
	p.timestamp = 0xdead_beef
	p.timestamp_diff = 0x00ff_ffff
	p.window_size = 0xffff_ffff
	wire := encode(&p)!
	assert wire.len == header_len + p.payload.len
	back := decode(wire)!
	assert back.typ == p.typ
	assert back.version == p.version
	assert back.connection_id == p.connection_id
	assert back.timestamp == p.timestamp
	assert back.timestamp_diff == p.timestamp_diff
	assert back.window_size == p.window_size
	assert back.seq_nr == p.seq_nr
	assert back.ack_nr == p.ack_nr
	assert back.payload == p.payload
	assert back.extensions.len == 0
}

// test_decode_rejects_malformed covers every decoder guard: short buffers,
// bad version and type, truncated extension headers and data, and an
// extension chain longer than the decoder's cap.
fn test_decode_rejects_malformed() {
	valid_header := [
		u8(0x21),
		0x00,
		0x12,
		0x34,
		0x01,
		0x02,
		0x03,
		0x04,
		0x00,
		0x00,
		0x05,
		0x00,
		0x00,
		0x01,
		0x00,
		0x00,
		0xff,
		0xff,
		0x00,
		0x00,
	]
	mut bad_version := valid_header.clone()
	bad_version[0] = 0x22
	mut bad_type := valid_header.clone()
	bad_type[0] = 0x51

	mut truncated_header := []u8{len: 21, init: 0} // byte 1 says an ext follows
	truncated_header[0] = 0x21
	truncated_header[1] = 1

	mut truncated_data := []u8{len: 23, init: 0} // ext claims 4 bytes, only 1 present
	truncated_data[0] = 0x21
	truncated_data[1] = 1
	truncated_data[21] = 4

	mut many_exts := []u8{len: 20 + 17 * 2, init: 0}
	many_exts[0] = 0x21
	many_exts[1] = 2
	for i in 0 .. 17 {
		mut next_kind := u8(2)
		if i == 16 {
			next_kind = 0
		}
		many_exts[20 + 2 * i] = next_kind
		many_exts[21 + 2 * i] = 0
	}

	inputs := [
		[]u8{},
		[]u8{len: 19, init: 0},
		bad_version,
		bad_type,
		truncated_header,
		truncated_data,
		many_exts,
	]
	for data in inputs {
		msg := utp_decode_error_msg(data)
		assert msg.starts_with('utp: '), 'malformed input was accepted: ${msg}'
	}
	assert utp_decode_error_msg(bad_version).contains('version')
	assert utp_decode_error_msg(bad_type).contains('type')
	assert utp_decode_error_msg(truncated_header).contains('truncated')
	assert utp_decode_error_msg(truncated_data).contains('truncated')
	assert utp_decode_error_msg(many_exts).contains('too many extensions')
}

fn test_decode_rejects_an_invalid_sack_length() {
	mut wire := []u8{len: 24, init: 0}
	wire[0] = 0x21
	wire[1] = sack_kind
	wire[20] = 0 // next extension: none
	wire[21] = 2 // a SACK must be at least four bytes and a multiple of four
	decode(wire) or {
		assert err.msg().contains('selective ACK length'), err.msg()
		return
	}
	assert false, 'a two-byte SACK must be rejected'
}

// test_encode_rejects_invalid_fields checks the three encoder guards.
fn test_encode_rejects_invalid_fields() {
	mut p := new_state(1, 2, 3, 4)
	p.version = 2
	assert utp_encode_error_msg(&p).contains('version'), 'bad version accepted'
	p.version = version
	p.typ = u8(st_syn + 1)
	assert utp_encode_error_msg(&p).contains('type'), 'bad type accepted'
	p.typ = st_state
	too_big := Extension{ kind: 1, data: []u8{len: 256, init: 0} }
	p.extensions = [too_big]
	assert utp_encode_error_msg(&p).contains('255'), 'oversized extension accepted'
}

// test_extension_length_boundary keeps the 255-byte wire length accepted;
// one more byte must be rejected by encode (checked above).
fn test_extension_length_boundary() {
	mut p := new_state(1, 2, 3, 4)
	// An unknown extension may have any length; SACK lengths are validated
	// separately by decode because BEP 29 requires multiples of four.
	max_ext := Extension{ kind: 2, data: []u8{len: 255, init: 0x7f} }
	p.extensions = [max_ext]
	wire := encode(&p)!
	assert wire.len == header_len + 2 + 255
	back := decode(wire)!
	assert back.extensions.len == 1
	assert back.extensions[0].data.len == 255
	assert back.extensions[0].data[254] == 0x7f
}

// test_constructor_clones_payload ensures later changes to a caller's buffer
// cannot change a packet already built from it.
fn test_constructor_clones_payload() {
	mut payload := [u8(1), 2, 3]
	p := new_data(1, 2, 3, 4, payload)
	payload[0] = 0xff
	assert p.payload == [u8(1), 2, 3], 'new_data must clone its payload'
}
