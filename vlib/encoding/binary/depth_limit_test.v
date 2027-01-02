import encoding.binary

struct DepthNode {
	children []DepthNode
}

fn put_le_u64(mut data []u8, v u64) {
	for i in 0 .. 8 {
		data << u8((v >> u64(i * 8)) & 0xff)
	}
}

// Recursive types must not exhaust the call stack when decoding untrusted data.
fn test_decode_binary_limits_recursion_depth() {
	mut data := []u8{cap: 1000 * 8}
	for _ in 0 .. 1000 {
		put_le_u64(mut data, 1)
	}
	put_le_u64(mut data, 0)
	_ := binary.decode_binary[DepthNode](data, binary.DecodeConfig{}) or {
		assert err.msg().contains('depth'), err.msg()
		return
	}
	assert false, 'expected a decode depth limit error'
}
