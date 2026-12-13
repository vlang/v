fn discard_test_bytes(size int, value u8) []u8 {
	bytes := []u8{len: size}
	// The new array owns bytes.len writable bytes.
	unsafe { vmemset(bytes.data, int(value), bytes.len) }
	return bytes
}

fn test_prealloc_discard_preserves_neighbors_and_writable_reservation() {
	mut bytes := discard_test_bytes(300_013, 0xa5)
	start := 10_003
	end := 210_017
	$if prealloc {
		unsafe { prealloc_discard_pages(&bytes[start], uint(end - start)) }
	}
	for i in 0 .. start {
		assert bytes[i] == 0xa5
	}
	for i in end .. bytes.len {
		assert bytes[i] == 0xa5
	}
	for i in start .. end {
		bytes[i] = u8(i)
	}
	for i in start .. end {
		assert bytes[i] == u8(i)
	}
}

fn test_prealloc_realloc_preserves_contents_and_neighbor_allocation() {
	$if prealloc {
		scope := unsafe { prealloc_scope_begin() }
		data := unsafe { malloc(131_101) }
		unsafe { vmemset(data, 0xa5, 131_101) }
		neighbor := discard_test_bytes(65_539, 0x3c)
		grown := unsafe { realloc_data(data, 131_101, 262_207) }
		for i in 0 .. 131_101 {
			assert unsafe { grown[i] } == 0xa5
		}
		for byte in neighbor {
			assert byte == 0x3c
		}
		unsafe { prealloc_scope_end(scope) }
	}
}

fn test_noslices_growth_preserves_tracked_slice() {
	mut bytes := discard_test_bytes(131_101, 0xa5)
	unsafe { bytes.flags.set(.noslices) }
	// Keep a borrowed view so growth must preserve the original buffer.
	borrowed := unsafe { bytes[0..bytes.len] }
	assert borrowed.data == bytes.data
	bytes << discard_test_bytes(131_101, 0x3c)
	assert borrowed.data != bytes.data
	assert borrowed.len == 131_101
	for byte in borrowed {
		assert byte == 0xa5
	}
	assert bytes[131_101] == 0x3c
}
