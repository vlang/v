module sha512

import crypto
import encoding.binary

fn test_checksum_into_with_large_cumulative_length() {
	input := []u8{len: chunk, init: u8(index * 7 + 1)}
	mut workspace := []u8{len: 2 * chunk}
	defer {
		// Release the two test-owned message buffers.
		unsafe {
			input.free()
			workspace.free()
		}
	}
	for variant in [crypto.Hash.sha512, .sha384, .sha512_224, .sha512_256]! {
		mut digest := new_digest(variant)
		mut reference := new_digest(variant)
		digest_len := digest.size()
		mut out := []u8{len: digest_len + 3, init: 0xaa}
		defer {
			// Release the state and destination buffer after these checks.
			unsafe {
				digest.free()
				reference.free()
				out.free()
			}
		}
		// Seed the cumulative counter to exercise large streams without hashing gigabytes.
		for base in [(u64(1) << 31) - u64(chunk), u64(1) << 31, u64(1) << 32, u64(1) << 40]! {
			for remainder in 0 .. chunk {
				data := input[..remainder]
				message_len := base + u64(remainder)

				// Build the reference message without using the digest's padding code or state.
				padded_len := if remainder + 1 + 16 <= chunk { chunk } else { 2 * chunk }
				// Borrow the workspace for this case and clear its previous padding.
				mut padded := unsafe { workspace[..padded_len] }
				unsafe { padded.reset() }
				copy(mut padded, data)
				padded[remainder] = 0x80
				binary.big_endian_put_u64_end(mut padded, message_len << 3)

				digest.reset()
				digest.write(data)!
				digest.len = message_len

				reference.reset()
				reference.write(padded)!

				digest.checksum_into(mut out)
				assert digest.h == reference.h, 'base=${base} remainder=${remainder} variant=${variant}'
				assert digest.nx == 0
				assert out.len == digest_len + 3 && out[digest_len] == 0xaa && out[digest_len + 1] == 0xaa && out[digest_len + 2] == 0xaa
			}
		}
	}
}
