module utp

fn test_build_sack_lsb_first_with_padding() {
	mut buffered := []BufferedPacket{}
	buffered << BufferedPacket{ seq_nr: u16(12), payload: []u8{} }
	buffered << BufferedPacket{ seq_nr: u16(15), payload: []u8{} }
	ext := build_sack(u16(10), buffered) or {
		panic('expected a SACK extension for packets beyond ack+1')
	}
	assert ext.kind == sack_kind, 'SACK extension has the wrong kind'
	assert ext.data.len == 4, 'SACK data must be padded to four bytes: ${ext.data.len}'
	first := ext.data[0]
	assert first == u8(9), 'bit 0 must be ack+2 and bit 3 ack+5: ${first}'
	second := ext.data[1]
	assert second == u8(0), 'padding bytes must be zero: ${second}'
}

fn test_build_sack_pads_past_one_word() {
	buffered := [BufferedPacket{ seq_nr: u16(44), payload: []u8{} }]
	ext := build_sack(u16(10), buffered) or {
		panic('expected a SACK extension for a packet 34 ahead')
	}
	assert ext.data.len == 8, 'five used bytes must pad to eight: ${ext.data.len}'
	assert (ext.data[4] & u8(1)) != 0, 'bit 32 belongs in byte 4 bit 0'
}

fn test_build_sack_stays_within_the_wire_length_limit() {
	// A sequence too far ahead cannot be represented in one v1 extension.
	far := [BufferedPacket{ seq_nr: u16(30000), payload: []u8{} }]
	assert build_sack(u16(0), far) == none, 'unrepresentable gaps must not build a SACK'

	// The highest representable offset still produces an encodable extension.
	edge := [BufferedPacket{ seq_nr: u16(2017), payload: []u8{} }]
	ext := build_sack(u16(0), edge) or {
		panic('a representable gap must still produce a SACK')
	}
	assert ext.data.len == 252, 'the largest SACK is 252 bytes: ${ext.data.len}'
	assert ext.data.len % 4 == 0, 'SACK length must be a multiple of four'
	mut packet := new_state(u16(1), u16(2), u16(0), u32(1000))
	packet.extensions << ext
	wire := encode(&packet) or {
		panic('a bounded SACK must always encode: ${err.msg()}')
	}
	assert wire.len == header_len + 2 + 252, 'the SACK must be on the wire'
}

fn test_build_sack_none_without_a_gap() {
	buffered := [BufferedPacket{ seq_nr: u16(11), payload: []u8{} }]
	_ = build_sack(u16(10), buffered) or {
		return
	}
	assert false, 'a packet at ack+1 must not produce a SACK'
}

fn test_sacked_bit_lookup() {
	mut bits := []u8{len: 4}
	bits[0] = u8(9)
	assert sacked(u16(10), bits, u16(12)), 'ack+2 must be set'
	assert sacked(u16(10), bits, u16(15)), 'ack+5 must be set'
	assert !sacked(u16(10), bits, u16(13)), 'ack+3 must be clear'
	assert !sacked(u16(10), bits, u16(11)), 'ack+1 is never sacked'
	assert !sacked(u16(10), bits, u16(60)), 'out of range bits must be false'
	assert !sacked(u16(10), []u8{}, u16(12)), 'an empty bitfield sacks nothing'
}

fn test_sack_bitfield_from_packet() {
	mut bits := []u8{len: 4}
	bits[0] = u8(5)
	mut p := Packet{
		typ:            u8(0)
		version:        u8(1)
		connection_id:  u16(7)
		timestamp:      u32(0)
		timestamp_diff: u32(0)
		window_size:    u32(0)
		seq_nr:         u16(1)
		ack_nr:         u16(10)
		payload:        []u8{}
		extensions:     [Extension{ kind: u8(2), data: []u8{len: 4} },
			Extension{ kind: sack_kind, data: bits }]
	}
	got := sack_bitfield(&p)
	assert got.len == 4, 'expected the SACK extension data: ${got.len}'
	assert got[0] == u8(5), 'expected the SACK bits'
	p.extensions = []Extension{}
	assert sack_bitfield(&p).len == 0, 'a packet without SACK must return empty data'
}
