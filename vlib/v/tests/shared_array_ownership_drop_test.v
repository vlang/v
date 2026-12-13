// vtest vflags: -d ownership -gc none

fn test_shared_array_drop() {
	shared values := [1, 2, 3]
	rlock values {
		assert values.map(it * 2) == [2, 4, 6]
	}
}
