module utp

// version is the only uTP protocol version implemented here (BEP 29 v1).
pub const version = u8(1)

// header_len is the fixed byte length of a uTP v1 header, before any
// extensions or payload.
pub const header_len = 20

// st_data marks a packet carrying payload bytes.
pub const st_data = u8(0)

// st_fin marks the graceful-close packet.
pub const st_fin = u8(1)

// st_state marks an ACK with no payload.
pub const st_state = u8(2)

// st_reset marks a connection-rejecting reset.
pub const st_reset = u8(3)

// st_syn marks the connection-opening packet.
pub const st_syn = u8(4)

// utp_max_extensions is the decoder's hard cap on extension count, so a
// malformed packet cannot make a caller allocate without bound.
const utp_max_extensions = 16

// Extension is one uTP header extension. `kind` is its BEP 29 type byte;
// `data` is its raw contents, limited to 255 bytes by the wire length field.
pub struct Extension {
pub:
	kind u8
	data []u8
}

// Packet is a decoded uTP v1 packet. All fields are writable so callers can
// fill in timestamps, window sizes and extensions before calling encode.
pub struct Packet {
pub mut:
	typ            u8
	version        u8
	connection_id  u16
	timestamp      u32
	timestamp_diff u32
	window_size    u32
	seq_nr         u16
	ack_nr         u16
	payload        []u8
	extensions     []Extension
}

// encode serializes packet into the BEP 29 v1 wire format: a 20-byte fixed
// header, a chain of `[next_kind, len, data...]` extensions, then the payload.
// It rejects a version other than 1, a type above st_syn, and any extension
// whose data exceeds 255 bytes (the width of the on-wire length field).
pub fn encode(packet &Packet) ![]u8 {
	if packet.version != version {
		return error('utp: unsupported version ${packet.version}, expected 1')
	}
	if packet.typ > st_syn {
		return error('utp: invalid packet type ${packet.typ}')
	}
	mut total := header_len + packet.payload.len
	for ext in packet.extensions {
		if ext.data.len > 255 {
			return error('utp: extension ${ext.kind} data too long: ${ext.data.len} bytes (max 255)')
		}
		total += 2 + ext.data.len
	}
	mut out := []u8{len: total}
	out[0] = u8((u16(packet.typ) << 4) | u16(packet.version & 0x0f))
	if packet.extensions.len > 0 {
		out[1] = packet.extensions[0].kind
	}
	utp_write_be16(mut out, 2, packet.connection_id)
	utp_write_be32(mut out, 4, packet.timestamp)
	utp_write_be32(mut out, 8, packet.timestamp_diff)
	utp_write_be32(mut out, 12, packet.window_size)
	utp_write_be16(mut out, 16, packet.seq_nr)
	utp_write_be16(mut out, 18, packet.ack_nr)
	mut off := header_len
	for i, ext in packet.extensions {
		if i + 1 < packet.extensions.len {
			out[off] = packet.extensions[i + 1].kind
		} else {
			out[off] = 0 // zero terminates the extension chain
		}
		out[off + 1] = u8(ext.data.len)
		for j, b in ext.data {
			out[off + 2 + j] = b
		}
		off += 2 + ext.data.len
	}
	for i, b in packet.payload {
		out[off + i] = b
	}
	return out
}

// decode parses a BEP 29 v1 packet from wire bytes. It rejects buffers
// shorter than the fixed header, a version other than 1, a type above
// st_syn, more than 16 extensions, and truncated extension headers or data.
// Slices copied out of `data` are clones, so the result outlives the buffer.
pub fn decode(data []u8) !Packet {
	if data.len < header_len {
		return error('utp: packet too short: ${data.len} bytes, need at least ${header_len}')
	}
	ver := data[0] & 0x0f
	if ver != version {
		return error('utp: unsupported version ${ver}, expected 1')
	}
	typ := data[0] >> 4
	if typ > st_syn {
		return error('utp: invalid packet type ${typ}')
	}
	mut next_kind := data[1]
	mut off := header_len
	mut extensions := []Extension{}
	for next_kind != 0 {
		if extensions.len >= utp_max_extensions {
			return error('utp: too many extensions (max ${utp_max_extensions})')
		}
		if off + 2 > data.len {
			return error('utp: truncated extension header at offset ${off}')
		}
		ext_len := int(data[off + 1])
		if next_kind == sack_kind && (ext_len < 4 || ext_len % 4 != 0) {
			return error('utp: malformed selective ACK length ${ext_len}')
		}
		if off + 2 + ext_len > data.len {
			return error('utp: truncated extension data at offset ${off}: need ${ext_len} bytes')
		}
		ext := Extension{
			kind: next_kind
			data: data[off + 2..off + 2 + ext_len].clone()
		}
		extensions << ext
		next_kind = data[off]
		off += 2 + ext_len
	}
	return Packet{
		typ:            typ
		version:        ver
		connection_id:  utp_read_be16(data, 2)
		timestamp:      utp_read_be32(data, 4)
		timestamp_diff: utp_read_be32(data, 8)
		window_size:    utp_read_be32(data, 12)
		seq_nr:         utp_read_be16(data, 16)
		ack_nr:         utp_read_be16(data, 18)
		payload:        data[off..].clone()
		extensions:     extensions
	}
}

// new_syn returns a connection-opening ST_SYN packet with the given receive
// connection id and sequence number; its ack number is zero.
pub fn new_syn(connection_id u16, seq_nr u16) Packet {
	return utp_new_packet(st_syn, connection_id, seq_nr, 0, 0, []u8{})
}

// new_state returns a payload-free ST_STATE acknowledgement carrying the
// peer's advertised window size.
pub fn new_state(connection_id u16, seq_nr u16, ack_nr u16, window_size u32) Packet {
	return utp_new_packet(st_state, connection_id, seq_nr, ack_nr, window_size, []u8{})
}

// new_data returns an ST_DATA packet carrying a clone of payload.
pub fn new_data(connection_id u16, seq_nr u16, ack_nr u16, window_size u32, payload []u8) Packet {
	return utp_new_packet(st_data, connection_id, seq_nr, ack_nr, window_size, payload)
}

// new_fin returns a graceful-close ST_FIN packet.
pub fn new_fin(connection_id u16, seq_nr u16, ack_nr u16, window_size u32) Packet {
	return utp_new_packet(st_fin, connection_id, seq_nr, ack_nr, window_size, []u8{})
}

// new_reset returns a connection-rejecting ST_RESET packet with a zero ack
// number and window size.
pub fn new_reset(connection_id u16, seq_nr u16) Packet {
	return utp_new_packet(st_reset, connection_id, seq_nr, 0, 0, []u8{})
}

// utp_new_packet is the shared constructor for the five packet types.
fn utp_new_packet(typ u8, connection_id u16, seq_nr u16, ack_nr u16, window_size u32, payload []u8) Packet {
	return Packet{
		typ:           typ
		version:       version
		connection_id: connection_id
		seq_nr:        seq_nr
		ack_nr:        ack_nr
		window_size:   window_size
		payload:       payload.clone()
		extensions:    []Extension{}
	}
}

// utp_write_be16 writes val into buf at off in network (big-endian) byte order.
fn utp_write_be16(mut buf []u8, off int, val u16) {
	buf[off] = u8(val >> 8)
	buf[off + 1] = u8(val & 0xff)
}

// utp_write_be32 writes val into buf at off in network (big-endian) byte order.
fn utp_write_be32(mut buf []u8, off int, val u32) {
	buf[off] = u8((val >> 24) & 0xff)
	buf[off + 1] = u8((val >> 16) & 0xff)
	buf[off + 2] = u8((val >> 8) & 0xff)
	buf[off + 3] = u8(val & 0xff)
}

// utp_read_be16 reads a big-endian u16 from buf at off.
fn utp_read_be16(buf []u8, off int) u16 {
	return (u16(buf[off]) << 8) | u16(buf[off + 1])
}

// utp_read_be32 reads a big-endian u32 from buf at off.
fn utp_read_be32(buf []u8, off int) u32 {
	return (u32(buf[off]) << 24) | (u32(buf[off + 1]) << 16) | (u32(buf[off + 2]) << 8) | u32(buf[off + 3])
}
