struct Padded[T] {
	pad [64 - sizeof(T) % 64]u8
mut:
	value T
}

struct Small {
	a int
	b u8
}

struct Pair[A, B] {
	a A
	b B
	z [sizeof(A) + sizeof(B)]u8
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

fn count_padding[T](padded &Padded[T]) int {
	mut count := 0
	for i, value in padded.pad {
		assert i == count
		assert value == 0
		count++
	}
	return count
}

fn test_iterate_over_field_with_sizeof_length() {
	a := Padded[[4]u64]{ value: [u64(1), 2, 3, 4]! }
	mut count := 0
	for value in a.pad {
		count += int(value) + 1
	}
	assert count == 32
	assert count_padding(&a) == 32
	assert count_padding(&Padded[[2][3]u8]{}) == 58
	assert count_padding(&Padded[Small]{}) == 64 - int(sizeof(Small) % 64)
	mut nested := 0
	pair := Pair[[2]u8, [3]u16]{}
	for value in pair.z {
		nested += int(value) + 1
	}
	assert nested == 8
}

fn test_sizeof_length_is_an_int() {
	a := Padded[[4]u64]{}
	b := Padded[Small]{}
	c := Padded[u64]{}
	assert '${a.pad.len}' == '32'
	assert '${b.pad.len}' == '${64 - int(sizeof(Small) % 64)}'
	assert '${c.pad.len}' == '56'
	length := b.pad.len
	assert length - 100 < 0
}

fn test_print_struct_with_sizeof_length() {
	pair := Pair[[1]u8, [1]u16]{ a: [u8(1)]!, b: [u16(2)]! }
	assert '${pair}'.contains('z: [0, 0, 0]')
}
