interface Counter {
mut:
	next() int
}

struct IncreasingCounter {
mut:
	value int
}

fn (mut counter IncreasingCounter) next() int {
	counter.value++
	return counter.value
}

struct DecreasingCounter {
mut:
	value int
}

fn (mut counter DecreasingCounter) next() int {
	counter.value--
	return counter.value
}

fn (mut counter Counter) next_twice() int {
	counter.next()
	return counter.next()
}

fn test_deref_mut_interface_in_loop() {
	increasing := &IncreasingCounter{}
	decreasing := &DecreasingCounter{ value: 10 }
	first := &Counter(increasing)
	second := &Counter(decreasing)

	mut counters := [first, second]
	mut observed := []int{}
	for mut counter in counters {
		observed << counter.next()
		observed << counter.next_twice()
	}
	assert observed == [1, 3, 9, 7]
	assert increasing.value == 3
	assert decreasing.value == 7
}
