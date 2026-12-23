struct Padded[T] {
	pad [64 - sizeof(T) % 64]u8
mut:
	value T
}

fn test_generic_struct_with_fixed_array_argument_and_sizeof_length() {
	d := Padded[u64]{ value: 1 }
	assert d.value == 1

	// The length expression nests a bracket inside `sizeof`: `[4]u64`.
	// It must stay one complete expression, and the field type must be `u8`,
	// not the mangled tail of the argument.
	a := Padded[[4]u64]{ value: [u64(1), 2, 3, 4]! }
	assert a.value == [u64(1), 2, 3, 4]
	assert a.pad.len == 64 - sizeof([4]u64) % 64
}
