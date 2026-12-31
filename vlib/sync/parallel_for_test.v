import sync

fn index_value(i int) i64 {
	return i64(i) * i64(i) - i64(i) / 2
}

fn sequential_values(n int) []i64 {
	mut expected := []i64{len: n}
	for i in 0 .. n {
		expected[i] = index_value(i)
	}
	return expected
}

fn run_range(n int, workers int) []i64 {
	mut out := []i64{len: n}
	mut out_ref := &out
	sync.parallel_for(0, n, fn [mut out_ref] (i int) {
		// Captured variables are immutable, but the pointer still reaches the
		// shared array. Every index is written by exactly one chunk.
		unsafe {
			out_ref[i] = index_value(i)
		}
	}, workers: workers)
	return out
}

fn test_empty_and_reversed_ranges_call_back_zero_times() {
	starts := [0, 0, 5, 7, max_int]
	ends := [0, -1, 4, 7, min_int]
	for workers in [1, 2, 8, 1000] {
		for idx in 0 .. starts.len {
			start := starts[idx]
			end := ends[idx]
			mut calls := []int{len: 1}
			mut calls_ref := &calls
			sync.parallel_for(start, end, fn [mut calls_ref] (i int) {
				unsafe {
					calls_ref[0]++
				}
			}, workers: workers)
			assert calls[0] == 0, 'start=${start} end=${end} workers=${workers}'
		}
	}
}

fn test_ranges_crossing_zero_and_near_int_limits() {
	for start in [min_int, -8, max_int - 17] {
		mut values := []int{len: 17}
		mut values_ref := &values
		sync.parallel_for(start, start + 17, fn [start, mut values_ref] (i int) {
			unsafe {
				values_ref[i - start] = i
			}
		}, workers: 3)
		assert values == []int{len: 17, init: start + index}
	}
}

fn test_single_worker_runs_sequentially_on_the_caller() {
	n := 50
	mut order := []int{len: n}
	mut next := []int{len: 1}
	mut order_ref := &order
	mut next_ref := &next
	sync.parallel_for(0, n, fn [mut order_ref, mut next_ref] (i int) {
		unsafe {
			order_ref[next_ref[0]] = i
			next_ref[0]++
		}
	}, workers: 1)
	assert order == []int{len: n, init: index}
}

fn test_matches_sequential_for_many_sizes() {
	// 0, 1 and prime sizes exercise empty, single and uneven chunks.
	sizes := [0, 1, 2, 3, 5, 7, 11, 13, 17, 31, 97, 101, 257, 1000, 4099]
	for n in sizes {
		expected := sequential_values(n)
		for workers in [1, 2, 3, 4, 8, 64] {
			assert run_range(n, workers) == expected, 'n=${n} workers=${workers}'
		}
	}
}

fn test_more_workers_than_items() {
	for n in [1, 2, 3, 5] {
		assert run_range(n, 1000) == sequential_values(n), 'n=${n}'
	}
}

fn test_default_and_negative_worker_counts() {
	n := 37
	expected := sequential_values(n)
	mut with_default := []i64{len: n}
	mut default_ref := &with_default
	sync.parallel_for(0, n, fn [mut default_ref] (i int) {
		unsafe {
			default_ref[i] = index_value(i)
		}
	})
	assert with_default == expected
	mut with_negative := []i64{len: n}
	mut negative_ref := &with_negative
	sync.parallel_for(0, n, fn [mut negative_ref] (i int) {
		unsafe {
			negative_ref[i] = index_value(i)
		}
	}, workers: -3)
	assert with_negative == expected
}

fn test_each_index_is_visited_exactly_once() {
	n := 200
	mut visits := []int{len: n}
	mut visits_ref := &visits
	sync.parallel_for(0, n, fn [mut visits_ref] (i int) {
		unsafe {
			visits_ref[i]++
		}
	}, workers: 7)
	assert visits == []int{len: n, init: 1}
}

fn test_range_with_nonzero_start() {
	mut out := []int{len: 20}
	mut out_ref := &out
	sync.parallel_for(5, 15, fn [mut out_ref] (i int) {
		unsafe {
			out_ref[i] = i
		}
	}, workers: 3)
	assert out[..5] == []int{len: 5}
	assert out[5..15] == []int{len: 10, init: index + 5}
	assert out[15..] == []int{len: 5}
}

fn churn(seed u64) u64 {
	mut v := seed
	for _ in 0 .. 64 {
		v = v * 6364136223846793005 + 1442695040888963407
	}
	return v
}

fn expected_churn(i int, shared_input []u64) u64 {
	return churn(shared_input[i % shared_input.len] + u64(i))
}

fn test_stress_repeated_runs_with_shared_reads() {
	shared_input := []u64{len: 128, init: index}
	values := [33, 64, 97, 128, 201]
	for round in 0 .. 30 {
		n := values[round % values.len]
		mut out := []u64{len: n}
		mut out_ref := &out
		sync.parallel_for(0, n, fn [shared_input, mut out_ref] (i int) {
			unsafe {
				out_ref[i] = expected_churn(i, shared_input)
			}
		}, workers: 8)
		for i in 0 .. n {
			assert out[i] == expected_churn(i, shared_input), 'round=${round} i=${i} n=${n}'
		}
	}
}
