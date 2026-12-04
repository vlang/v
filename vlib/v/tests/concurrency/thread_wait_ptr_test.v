import math { sqrt }

fn get_hypot(a f64, b f64, start chan bool) f64 {
	_ := <-start or { panic(err) }
	return sqrt(a * a + b * b)
}

fn test_wait_on_pointer_to_thread_array() {
	worker_count := 32
	start := chan bool{cap: worker_count}
	mut threads := &[]thread f64{}
	for num in 1 .. worker_count + 1 {
		worker := go get_hypot(num, num, start)
		threads << worker
	}
	// Release the workers after collecting all their handles.
	for _ in 0 .. worker_count {
		start <- true
	}
	results := threads.wait()
	assert results.len == worker_count
	assert results[0] == 1.4142135623730951
	for i, result in results {
		n := f64(i + 1)
		assert result == sqrt(2 * n * n)
	}
}
