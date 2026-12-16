@[aligned: 16; size: 32]
struct LayoutRecord {
	tag u8 @[offset: 2]
mut:
	value u32 @[offset: 12]
	count u16
}

@[packed; size: 9]
struct PackedRecord {
	tag   u8
	value u32 @[offset: 3]
}

struct OffsetRecord {
	tag   u8
	value f64 @[offset: 16]
}

@[size: 12]
struct SizedRecord {
	value i32
}

struct WideRecord {
	tag   u8
	value u128 @[offset: 32]
}

fn test_explicit_struct_layout() {
	assert sizeof(WideRecord) == 48
	assert __offsetof(WideRecord, value) == 32
	assert sizeof(LayoutRecord) == 32
	assert __offsetof(LayoutRecord, tag) == 2
	assert __offsetof(LayoutRecord, value) == 12
	assert __offsetof(LayoutRecord, count) == 16
	mut records := [2]LayoutRecord{}
	records[0] = LayoutRecord{ tag: 5, value: 42, count: 6 }
	records[1].value = 77
	assert records[0].tag == 5
	assert records[0].value == 42
	assert records[0].count == 6
	assert records[1].value == 77
	// Compare addresses while both elements are alive in the same fixed array.
	stride := unsafe { uint(&records[1].value) - uint(&records[0]) }
	assert stride == 44
	assert sizeof(PackedRecord) == 9
	assert __offsetof(PackedRecord, value) == 3
	packed := PackedRecord{ tag: 1, value: 123 }
	assert packed.value == 123
	assert sizeof(OffsetRecord) == 24
	assert __offsetof(OffsetRecord, value) == 16
	assert sizeof(SizedRecord) == 12
}
