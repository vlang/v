struct UnsafeCopyPair {
	value int
}

fn (p UnsafeCopyPair) pair() (int, bool) {
	return p.value, true
}

struct UnsafeCopyTextPair {
	value string
}

fn (p UnsafeCopyTextPair) pair() (string, bool) {
	return p.value, p.value != ''
}

fn unsafe_copy_pair[T, U](value T, fallback U) U {
	mut copy := unsafe { value }
	item, ok := copy.pair()
	if ok {
		return item
	}
	return fallback
}

fn unsafe_copy_immutable_pair[T](value T) int {
	copy := unsafe { T(value) }
	item, ok := copy.pair()
	if ok {
		return item
	}
	return -1
}

fn test_generic_unsafe_copy_multi_return() {
	assert unsafe_copy_pair(UnsafeCopyPair{7}, -1) == 7
	assert unsafe_copy_pair(UnsafeCopyTextPair{'hello'}, 'fallback') == 'hello'
	assert unsafe_copy_pair(UnsafeCopyTextPair{''}, 'fallback') == 'fallback'
	assert unsafe_copy_immutable_pair(UnsafeCopyPair{42}) == 42
}
