fn indirect_make_row(k int) [4]int {
	return [k, k + 1, k + 2, k + 3]
}

struct IndirectRowFactory {
	make fn (int) [4]int @[required]
}

fn test_indirect_fixed_array_return() {
	f := indirect_make_row
	assert f(5) == [5, 6, 7, 8]!
	factory := IndirectRowFactory{ make: indirect_make_row }
	assert factory.make(9) == [9, 10, 11, 12]!
	funcs := [indirect_make_row]
	assert funcs[0](3) == [3, 4, 5, 6]!
	offset := 20
	closure := fn [offset] (n int) [4]int {
		return [n, offset, n + offset, n - offset]!
	}
	assert closure(4) == [4, 20, 24, -16]!
}
