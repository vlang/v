struct LayoutPair16 {
	a u8
	b u16
}

struct LayoutPair128 {
	a u8
	b i128
}

@[packed]
struct LayoutPacked {
	a u8
	b u64
}

struct LayoutPackedContainer {
	a u8
	b LayoutPacked
	c u8
}

fn test_primitive_field_alignment() {
	assert sizeof(LayoutPair16) == 4
	assert __offsetof(LayoutPair16, b) == 2
	assert sizeof(LayoutPair128) == 32
	assert __offsetof(LayoutPair128, b) == 16
	pairs := [LayoutPair16{1, 0x1234}, LayoutPair16{2, 0x5678}]
	assert pairs[0].a == 1
	assert pairs[0].b == 0x1234
	assert pairs[1].a == 2
	assert pairs[1].b == 0x5678
}

fn test_packed_struct_layout() {
	assert sizeof(LayoutPacked) == 9
	assert __offsetof(LayoutPacked, b) == 1
	assert sizeof(LayoutPackedContainer) == 11
	assert __offsetof(LayoutPackedContainer, b) == 1
	assert __offsetof(LayoutPackedContainer, c) == 10
	p := LayoutPacked{1, u64(0x12345678)}
	assert p.a == 1
	assert p.b == 0x12345678
}
