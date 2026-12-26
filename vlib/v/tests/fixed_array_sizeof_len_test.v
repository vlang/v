struct Sized {
	pad [64 - sizeof([4]u64) % 64]u8
mut:
	value [4]u64
}

struct Padded[T] {
	pad [64 - sizeof(T) % 64]u8
mut:
	value T
}

fn test_fixed_array_length_with_nested_sizeof() {
	s := Sized{}
	assert s.pad.len == 32
	assert s.value.len == 4
}

fn test_generic_fixed_array_length_with_sizeof() {
	p := Padded[[4]u64]{
		value: [u64(1), 2, 3, 4]!
	}
	assert p.pad.len == 32
	q := Padded[u64]{
		value: 7
	}
	assert q.pad.len == 56
}

struct Separated {
	pad [1_024 - sizeof(u64)]u8
}

fn test_fixed_array_numeric_separators_with_sizeof() {
	s := Separated{}
	assert s.pad[0] == 0
}
