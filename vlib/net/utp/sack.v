module utp

// sack_kind is the BEP 29 extension type used for selective acknowledgements.
pub const sack_kind = u8(1)

// max_sack_bits is the largest bitfield that still fits in a v1 extension:
// 2016 bits = 252 bytes, a multiple of four and below the 255-byte wire limit.
const max_sack_bits = 2016

// build_sack encodes the out-of-order packets in `buffered` relative to
// `ack_nr` as a BEP 29 selective ACK extension. Bit 0 of byte 0 represents
// `ack_nr + 2`, bits are filled least-significant bit first, and the data is
// padded to a whole number of 4-byte words. It returns none when no buffered
// packet lies at least two sequence numbers ahead of `ack_nr`.
pub fn build_sack(ack_nr u16, buffered []BufferedPacket) ?Extension {
	mut max_index := -1
	for p in buffered {
		delta := int(seq_diff(p.seq_nr, ack_nr))
		if delta >= 2 && delta - 2 < max_sack_bits {
			idx := delta - 2
			if idx > max_index {
				max_index = idx
			}
		}
	}
	if max_index < 0 {
		return none
	}

	mut nbytes := (max_index / 8) + 1
	remainder := nbytes % 4
	if remainder != 0 {
		nbytes += 4 - remainder
	}
	mut bits := []u8{len: nbytes}
	for p in buffered {
		delta := int(seq_diff(p.seq_nr, ack_nr))
		if delta < 2 || delta - 2 >= max_sack_bits {
			continue
		}
		idx := delta - 2
		bits[idx / 8] = bits[idx / 8] | u8(1 << (idx % 8))
	}
	return Extension{ kind: sack_kind, data: bits }
}

// sacked reports whether `seq_nr` is marked in `bitfield`, a BEP 29 SACK
// bitfield anchored at `ack_nr`. Sequence numbers at or before `ack_nr + 1`
// are already covered by the cumulative ACK and are never considered SACKed.
pub fn sacked(ack_nr u16, bitfield []u8, seq_nr u16) bool {
	delta := int(seq_diff(seq_nr, ack_nr))
	if delta < 2 || bitfield.len == 0 {
		return false
	}
	idx := delta - 2
	byte_index := idx / 8
	if byte_index >= bitfield.len {
		return false
	}
	mask := u8(1 << (idx % 8))
	return (bitfield[byte_index] & mask) != 0
}

// sack_bitfield returns the data of the first extension in `packet` whose kind
// is `sack_kind`, or an empty slice when the packet carries no SACK extension.
pub fn sack_bitfield(packet &Packet) []u8 {
	for ext in packet.extensions {
		if ext.kind == sack_kind {
			return ext.data.clone()
		}
	}
	return []u8{}
}
