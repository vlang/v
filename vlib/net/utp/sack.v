module utp

import math

// BEP 29's first bit is ack_nr + 2, and bits within each byte are LSB first.
// The extension length is one byte and must be divisible by four.
const max_sack_bytes = 252
const max_reorder_distance = max_sack_bytes * 8 + 1

fn make_sack(ack u16, sequences []u16) []u8 {
	mut last_bit := -1
	for seq in sequences {
		distance := seq_distance(ack, seq)
		if distance >= 2 && distance <= max_reorder_distance {
			last_bit = math.max(last_bit, distance - 2)
		}
	}
	if last_bit < 0 {
		return []u8{}
	}
	mut mask := []u8{len: (last_bit / 32 + 1) * 4}
	for seq in sequences {
		bit := seq_distance(ack, seq) - 2
		if bit >= 0 && bit < mask.len * 8 {
			mask[bit / 8] |= u8(1 << (bit % 8))
		}
	}
	return mask
}

fn sack_contains(ack u16, mask []u8, seq u16) bool {
	bit := seq_distance(ack, seq) - 2
	return bit >= 0 && bit < mask.len * 8 && mask[bit / 8] & u8(1 << (bit % 8)) != 0
}
