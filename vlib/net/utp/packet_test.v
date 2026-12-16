module utp

fn test_literal_wire_vector() ! {
	wire := [u8(0x01), 0, 0x12, 0x34, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 0xde,
		0xad, 0xbe, 0xef]
	packet := decode_packet(wire)!
	assert packet.kind == .data
	assert packet.connection_id == 0x1234
	assert packet.timestamp == 0x01020304
	assert packet.timestamp_difference == 0x05060708
	assert packet.window_size == 0x090a0b0c
	assert packet.seq_nr == 0x0d0e
	assert packet.ack_nr == 0x0f10
	assert packet.payload == [u8(0xde), 0xad, 0xbe, 0xef]
	encoded := packet.encode()!
	assert encoded == wire
}

fn test_extension_chain_wire_vector_and_unknown_extensions() ! {
	wire := [u8(0x21), 42, 0x12, 0x34, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 4, 0, 0, 1, 0, 2, 1, 1, 0xaa,
		0, 4, 0x81, 1, 0, 0x80]
	packet := decode_packet(wire)!
	assert packet.extensions.len == 2
	assert packet.extensions[0] == Extension{ kind: 42, data: [u8(0xaa)] }
	assert packet.selective_ack() == [u8(0x81), 1, 0, 0x80]
	encoded := packet.encode()!
	assert encoded == wire
	for end in 0 .. wire.len {
		if _ := decode_packet(wire[..end]) {
			assert false, 'truncated extension chain accepted at ${end}'
		}
	}
}

fn test_malformed_headers_extensions_and_payloads() ! {
	// Construct an invalid discriminator only to exercise encoder validation.
	mut invalid_code := u8(PacketType.syn)
	invalid_code++
	invalid_kind := unsafe { PacketType(invalid_code) }
	if _ := (Packet{ kind: invalid_kind }).encode() {
		assert false, 'unknown packet type encoded'
	}
	valid := Packet{ kind: .state }.encode()!
	for first in [u8(0x22), 0x51, 0xf1] {
		mut bad := valid.clone()
		bad[0] = first
		if _ := decode_packet(bad) {
			assert false, 'bad type or version accepted'
		}
	}
	for length in [0, 1, 3, 5] {
		mut bad := valid.clone()
		bad[1] = 1
		bad << [u8(0), u8(length)]
		bad << []u8{len: length}
		if _ := decode_packet(bad) {
			assert false, 'bad SACK length accepted'
		}
	}
	for kind in [PacketType.syn, .state, .reset] {
		if _ := (Packet{ kind: kind, payload: [u8(1)] }).encode() {
			assert false, 'control payload accepted'
		}
	}
	if _ := (Packet{ kind: .data }).encode() {
		assert false, 'empty DATA accepted'
	}
	if _ := (Packet{ kind: .state, extensions: [Extension{ kind: 0 }] }).encode() {
		assert false, 'terminator used as an extension type'
	}
	if _ := (Packet{
		kind:       .state
		extensions: [Extension{ kind: 1, data: [u8(0), 0, 0, 0] },
			Extension{ kind: 1, data: [u8(0), 0, 0, 0] }]
	}).encode() {
		assert false, 'duplicate SACK accepted'
	}
	mut excessive := valid.clone()
	excessive[1] = 42
	for _ in 0 .. max_extensions {
		excessive << [u8(42), 0]
	}
	excessive << [u8(0), 0]
	if _ := decode_packet(excessive) {
		assert false, 'excessive extension chain accepted'
	}
}

fn test_packet_round_trips_and_decode_owns_bytes() ! {
	for kind in [PacketType.data, .fin, .state, .reset, .syn] {
		packet := Packet{
			kind:          kind
			connection_id: 65535
			timestamp:     0xffffffff
			seq_nr:        65535
			payload:       if kind in [.data, .fin] { 'hello'.bytes() } else { []u8{} }
		}
		mut wire := packet.encode()!
		decoded := decode_packet(wire)!
		assert decoded == packet
		if wire.len > header_size {
			wire[header_size] = 0
			assert decoded.payload.bytestr() == 'hello'
		}
	}
}

fn test_sequence_ordering_and_wrap_for_every_sequence() {
	for n in 0 .. 65536 {
		seq := u16(n)
		assert seq_distance(seq, seq_add(seq, 1)) == 1
		assert seq_distance(seq, seq_add(seq, 65535)) == 65535
		assert seq_before(seq, seq_add(seq, 32767))
		assert !seq_before(seq_add(seq, 32767), seq)
		assert !seq_before(seq, seq)
		assert !seq_before(seq, seq_add(seq, 32768))
		assert !seq_before(seq_add(seq, 32768), seq)
	}
	assert seq_add(65535, 1) == 0
}

fn test_timestamp_wrap_and_saturating_deadlines() {
	assert timestamp_difference(10, 0xfffffff0) == 26
	assert delay_before(0xfffffff0, 10)
	assert !delay_before(10, 0xfffffff0)
	assert deadline_after(100, 500) == 600
	assert deadline_after(u64(0xfffffffffffffffe), 5) == u64(0xffffffffffffffff)
}
