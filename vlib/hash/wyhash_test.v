import hash

// wyhash_reference restates the documented algorithm with plain slice
// indexing: no pointer arithmetic, and one loop for the tail instead of the
// unrolled chain in the implementation.
fn wyhash_reference(key []u8, seed u64) u64 {
	mut h := seed ^ u64(0x2d358dccaa6c78a5) ^ (u64(key.len) * u64(0x9e3779b97f4a7c15))
	mut off := 0
	for key.len - off >= 8 {
		mut w := u64(0)
		for i in 0 .. 8 {
			w |= u64(key[off + i]) << (8 * i)
		}
		h = (h ^ w) * u64(0xa0761d6478bd642f)
		h ^= h >> 29
		off += 8
	}
	if off < key.len {
		mut v := u64(0)
		for i in 0 .. key.len - off {
			v |= u64(key[off + i]) << (8 * i)
		}
		h = (h ^ v) * u64(0xe7037ed1a0b428db)
		h ^= h >> 29
	}
	h *= u64(0x8ebc6af09c88c6e3)
	h ^= h >> 32
	h *= u64(0x589965cc75374cc3)
	h ^= h >> 29
	return h
}

fn test_wyhash_empty_input() {
	// Empty input skips both the 8-byte loop and the tail.
	empty := []u8{}
	assert hash.sum64(empty, 0) == u64(0x5a190097b2ac785b)
	assert hash.sum64_string('', 0) == u64(0x5a190097b2ac785b)
	assert hash.wyhash_c(empty.data, 0, 0) == u64(0x5a190097b2ac785b)
}

fn test_wyhash_matches_c_reference_vectors() {
	// Expected values were produced by the C `wyhash` helper that the C
	// backend emits (see vlib/v/gen/c/cleanc.v), called with the `_wyp`
	// secret, so they do not depend on this V implementation.
	assert hash.sum64_string('a', 0) == u64(0xab03b363152c8e57)
	assert hash.sum64_string('ab', 0) == u64(0xa9bec2c55f75478e)
	assert hash.sum64_string('abc', 0) == u64(0x95f7c8660aa9aeaa)
	assert hash.sum64_string('123456789', 0) == u64(0xefe8fb28c476d8a5)
	assert hash.sum64_string('123456789', 0x9e3779b97f4a7c15) == u64(0x38c9fd727e0d5037)
	// Multi-block inputs: exactly two words, two words plus one tail byte,
	// and a length that is not a multiple of the word size.
	assert hash.sum64_string('abcdefghijklmnop', 0) == u64(0x3c382ca798145171)
	assert hash.sum64_string('abcdefghijklmnopq', 0) == u64(0xa0a09bb70a639879)
	assert hash.sum64_string('The quick brown fox jumps over the lazy dog', 12345) == u64(0x9a2473eee0ace2fe)
}

fn test_wyhash_matches_reference_at_every_length() {
	mut data := []u8{len: 41}
	for i in 0 .. data.len {
		data[i] = u8(i * 37 + 11)
	}
	for n in 0 .. data.len + 1 {
		// The hash functions only read the key, so no copy is needed.
		key := unsafe { data[..n] }
		for seed in [u64(0), 1, 0x9e3779b97f4a7c15, u64(0xffffffffffffffff)] {
			assert hash.sum64(key, seed) == wyhash_reference(key, seed)
		}
	}
}

fn test_wyhash_string_and_bytes_entry_points_agree() {
	for text in ['', 'a', 'exactly8', 'more than eight bytes', 'multibyte ü'] {
		assert hash.sum64_string(text, 7) == hash.sum64(text.bytes(), 7)
	}
}

fn test_wyhash_direct_pointer_matches_sum64() {
	data := 'direct pointer'.bytes()
	assert hash.wyhash_c(data.data, u64(data.len), 42) == hash.sum64(data, 42)
}
