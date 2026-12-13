fn wait_for_start(start chan bool, index int) f64 {
	_ := <-start or { panic(err) }
	return f64(index) + 0.5
}

fn test_array_of_threads_wait() {
	empty_slots := 16
	worker_count := 15
	start := chan bool{cap: worker_count}
	// An explicit length leaves empty handles at the front of the array (#12350).
	mut workers := []thread f64{len: empty_slots, cap: empty_slots}
	for i in 0 .. worker_count {
		workers << spawn wait_for_start(start, i)
	}
	// Release the workers once the array holds every handle.
	for _ in 0 .. worker_count {
		start <- true
	}

	results := workers.wait()
	assert results.len == empty_slots + worker_count
	assert results[..empty_slots] == []f64{len: empty_slots}
	for i, result in results[empty_slots..] {
		assert result == f64(i) + 0.5
	}
}
