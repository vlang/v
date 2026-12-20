// Tests for the index helpers the compiler emits for fixed arrays and slices
// indexed by 64 bit integers.
module builtin

fn test_fixed_array_index_with_64_bit_indexes() {
	a := [10, 20, 30]!
	i := i64(1)
	assert a[i] == 20
	u := u64(2)
	assert a[u] == 30
}

fn test_slice_with_64_bit_indexes() {
	a := [1, 2, 3, 4]
	i := i64(1)
	assert a[i..] == [2, 3, 4]
	u := u64(2)
	assert a[u64(0)..u] == [1, 2]
}
