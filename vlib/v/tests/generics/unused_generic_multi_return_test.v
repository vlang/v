struct UnusedBox[T] {
	value T
}

// These signatures must compile even when neither specialization is needed.
fn unused_pair(n int) (UnusedBox[int], int) {
	return UnusedBox[int]{n}, n
}

fn unused_result_pair(n u8) !(UnusedBox[u8], int) {
	return UnusedBox[u8]{n}, int(n)
}

fn used_pair(n string) (UnusedBox[string], int) {
	return UnusedBox[string]{n}, n.len
}

fn test_unused_generic_multi_return() {
	box, length := used_pair('abc')
	assert box.value == 'abc'
	assert length == 3
}
