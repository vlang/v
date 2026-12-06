module websocket

fn test_frame_unmask_all_alignments_lengths_and_masks() {
	alignment_count := 16
	max_size := 256
	trailing_bytes := 16
	pattern := []u8{len: alignment_count - 1 + max_size + trailing_bytes, init: u8(index % 256)}
	mut seed := u64(47631)
	mut mask := []u8{len: 4}
	for alignment in 0 .. alignment_count {
		for size in 0 .. max_size + 1 {
			for i in 0 .. 4 {
				seed = seed * u64(6364136223846793005) + 1
				mask[i] = u8(seed >> 32)
			}
			original := pattern[..alignment + size + trailing_bytes]
			mut buffer := original.clone()
			expected := []u8{len: size, init: pattern[alignment + index] ^ mask[index % 4]}
			mut payload := unsafe { buffer[alignment..alignment + size] }
			frame_unmask(mut payload, mask)
			assert payload == expected
			assert buffer[..alignment] == original[..alignment]
			assert buffer[alignment + size..] == original[alignment + size..]
			frame_unmask(mut payload, mask)
			assert buffer == original
		}
	}
}

fn test_frame_unmask_large_boundaries_and_known_masks() {
	sizes := [511, 512, 513, 1023, 1024, 1025, 4095, 4096, 4097, 65535, 65536, 65537]
	alignment_count := 8
	trailing_bytes := 16
	pattern := []u8{len: sizes.last() + alignment_count - 1 + trailing_bytes, init: u8(index % 251)}
	for mask in [[u8(0), 0, 0, 0], [u8(255), 255, 255, 255], [u8(0), 255, 0, 255],
		[u8(0x37), 0xfa, 0x21, 0x3d]] {
		for alignment in 0 .. alignment_count {
			// The shorter cases use prefixes of the largest expected payload.
			expected_bytes := []u8{len: sizes.last(), init: pattern[alignment + index] ^ mask[index % 4]}
			for size in sizes {
				original := pattern[..alignment + size + trailing_bytes]
				mut buffer := original.clone()
				expected := expected_bytes[..size]
				mut payload := unsafe { buffer[alignment..alignment + size] }
				frame_unmask(mut payload, mask)
				assert payload == expected
				assert buffer[..alignment] == original[..alignment]
				assert buffer[alignment + size..] == original[alignment + size..]
				frame_unmask(mut payload, mask)
				assert buffer == original
			}
		}
	}
}
