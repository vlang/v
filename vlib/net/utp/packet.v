// utp implements caller-driven BEP 29 version 1 reliable UDP transport.
// The caller supplies monotonic microsecond timestamps and performs all I/O.
module utp

pub const header_size = 20
const max_datagram_size = 65507
const max_extensions = 16
const sack_extension = u8(1)

pub enum PacketType as u8 {
	data  = 0
	fin   = 1
	state = 2
	reset = 3
	syn   = 4
}

// Extension is one BEP 29 linked extension. Unknown kinds are preserved.
pub struct Extension {
pub:
	kind u8
	data []u8
}

// Packet contains the version 1 header, extensions, and application payload.
pub struct Packet {
pub:
	kind                 PacketType
	connection_id        u16
	timestamp            u32
	timestamp_difference u32
	window_size          u32
	seq_nr               u16
	ack_nr               u16
	extensions           []Extension
	payload              []u8
}

fn read_u16(data []u8, offset int) u16 {
	return (u16(data[offset]) << 8) | u16(data[offset + 1])
}

fn read_u32(data []u8, offset int) u32 {
	return (u32(data[offset]) << 24) | (u32(data[offset + 1]) << 16) |
		(u32(data[offset + 2]) << 8) | u32(data[offset + 3])
}

fn put_u16(mut data []u8, offset int, value u16) {
	data[offset] = u8(value >> 8)
	data[offset + 1] = u8(value & 0xff)
}

fn put_u32(mut data []u8, offset int, value u32) {
	data[offset] = u8(value >> 24)
	data[offset + 1] = u8((value >> 16) & 0xff)
	data[offset + 2] = u8((value >> 8) & 0xff)
	data[offset + 3] = u8(value & 0xff)
}

fn validate_extension(kind u8, data []u8) ! {
	if kind == 0 || data.len > 255 {
		return error('utp: invalid extension')
	}
	if kind == sack_extension && (data.len < 4 || data.len % 4 != 0) {
		return error('utp: selective ACK length must be a positive multiple of four')
	}
}

fn validate_payload(kind PacketType, payload []u8) ! {
	if u8(kind) > u8(PacketType.syn) {
		return error('utp: unsupported packet type')
	}
	if kind == .data && payload.len == 0 {
		return error('utp: DATA requires a payload')
	}
	if kind in [.syn, .state, .reset] && payload.len != 0 {
		return error('utp: control packet has a payload')
	}
}

// decode_packet parses one UDP payload, rejecting truncated or invalid packets.
// Its byte slices are independent of data. At most 16 extensions are accepted.
pub fn decode_packet(data []u8) !Packet {
	if data.len < header_size || data.len > max_datagram_size {
		return error('utp: invalid datagram length')
	}
	if data[0] & 0x0f != 1 || data[0] >> 4 > u8(PacketType.syn) {
		return error('utp: unsupported packet type or version')
	}
	kind := match data[0] >> 4 {
		0 { PacketType.data }
		1 { PacketType.fin }
		2 { PacketType.state }
		3 { PacketType.reset }
		else { PacketType.syn }
	}
	mut extensions := []Extension{}
	mut extension := data[1]
	mut offset := header_size
	mut has_sack := false
	for extension != 0 {
		if extensions.len >= max_extensions || data.len - offset < 2 {
			return error('utp: truncated or excessive extension chain')
		}
		next := data[offset]
		length := int(data[offset + 1])
		offset += 2
		if length > data.len - offset {
			return error('utp: truncated extension payload')
		}
		bytes := data[offset..offset + length]
		validate_extension(extension, bytes)!
		if extension == sack_extension {
			if has_sack {
				return error('utp: duplicate selective ACK extension')
			}
			has_sack = true
		}
		extensions << Extension{ kind: extension, data: bytes.clone() }
		offset += length
		extension = next
	}
	payload := data[offset..].clone()
	validate_payload(kind, payload)!
	return Packet{
		kind:                 kind
		connection_id:        read_u16(data, 2)
		timestamp:            read_u32(data, 4)
		timestamp_difference: read_u32(data, 8)
		window_size:          read_u32(data, 12)
		seq_nr:               read_u16(data, 16)
		ack_nr:               read_u16(data, 18)
		extensions:           extensions
		payload:              payload
	}
}

// encode returns the BEP 29 version 1 wire representation of this packet.
pub fn (packet Packet) encode() ![]u8 {
	validate_payload(packet.kind, packet.payload)!
	if packet.extensions.len > max_extensions {
		return error('utp: excessive extension chain')
	}
	mut length := header_size + packet.payload.len
	mut has_sack := false
	for extension in packet.extensions {
		validate_extension(extension.kind, extension.data)!
		if extension.kind == sack_extension {
			if has_sack {
				return error('utp: duplicate selective ACK extension')
			}
			has_sack = true
		}
		length += 2 + extension.data.len
	}
	if length > max_datagram_size {
		return error('utp: datagram exceeds UDP payload limit')
	}
	mut data := []u8{len: header_size, cap: length}
	data[0] = (u8(packet.kind) << 4) | 1
	data[1] = if packet.extensions.len == 0 { u8(0) } else { packet.extensions[0].kind }
	put_u16(mut data, 2, packet.connection_id)
	put_u32(mut data, 4, packet.timestamp)
	put_u32(mut data, 8, packet.timestamp_difference)
	put_u32(mut data, 12, packet.window_size)
	put_u16(mut data, 16, packet.seq_nr)
	put_u16(mut data, 18, packet.ack_nr)
	for i, extension in packet.extensions {
		next := if i + 1 == packet.extensions.len { u8(0) } else { packet.extensions[i + 1].kind }
		data << [next, u8(extension.data.len)]
		data << extension.data
	}
	data << packet.payload
	return data
}

fn (packet Packet) selective_ack() []u8 {
	for extension in packet.extensions {
		if extension.kind == sack_extension {
			return extension.data
		}
	}
	return []u8{}
}
