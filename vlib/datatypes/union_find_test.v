module datatypes

import math

fn test_union_find_initial_state() {
	mut uf := new_union_find[string]()
	assert uf.len() == 0
	assert uf.is_empty() == true
	assert uf.components() == 0
	assert uf.contains('missing') == false
	assert uf.find('missing') == none
	assert uf.connected('missing', 'other') == false
}

fn test_union_find_add_and_singleton() {
	mut uf := new_union_find[string]()
	uf.add('a')
	assert uf.len() == 1
	assert uf.is_empty() == false
	assert uf.components() == 1
	assert uf.contains('a') == true
	assert uf.contains('b') == false
	assert uf.find('a') or { '' } == 'a'
	assert uf.connected('a', 'a') == true

	// Adding an existing element is idempotent.
	uf.add('a')
	assert uf.len() == 1
	assert uf.components() == 1

	uf.add('b')
	assert uf.len() == 2
	assert uf.components() == 2
	assert uf.find('b') or { '' } == 'b'
	assert uf.connected('a', 'b') == false
}

fn test_union_find_basic_union() {
	mut uf := new_union_find[int]()
	uf.add(1)
	uf.add(2)
	uf.add(3)
	assert uf.components() == 3

	assert uf.union(1, 2) == true
	assert uf.connected(1, 2) == true
	assert uf.connected(2, 1) == true
	assert uf.connected(1, 3) == false
	assert uf.len() == 3
	assert uf.components() == 2

	// Repeating an existing union is a no-op.
	assert uf.union(1, 2) == false
	assert uf.union(2, 1) == false
	assert uf.components() == 2

	assert (uf.find(1) or { -1 }) == (uf.find(2) or { -2 })
	assert uf.find(3) or { -1 } != uf.find(1) or { -1 }
}

fn test_union_find_union_inserts_missing_elements() {
	mut uf := new_union_find[string]()
	assert uf.union('a', 'b') == true
	assert uf.contains('a') == true
	assert uf.contains('b') == true
	assert uf.len() == 2
	assert uf.components() == 1
	assert uf.connected('a', 'b') == true

	assert uf.union('b', 'c') == true
	assert uf.contains('c') == true
	assert uf.len() == 3
	assert uf.components() == 1
	assert uf.connected('a', 'c') == true
	assert uf.connected('c', 'b') == true

	assert uf.union('c', 'c') == false
	assert uf.len() == 3
}

fn test_union_find_connected_does_not_insert() {
	mut uf := new_union_find[string]()
	uf.add('a')
	assert uf.connected('a', 'missing') == false
	assert uf.connected('missing', 'a') == false
	assert uf.connected('missing', 'missing') == false
	assert uf.contains('missing') == false
	assert uf.len() == 1
	assert uf.find('missing') == none
	assert uf.components() == 1
}

fn test_union_find_transitive_merges() {
	mut uf := new_union_find[int]()
	for i in 0 .. 10 {
		uf.add(i)
	}
	assert uf.components() == 10

	assert uf.union(0, 1) == true
	assert uf.union(2, 3) == true
	assert uf.union(4, 5) == true
	assert uf.union(6, 7) == true
	assert uf.union(8, 9) == true
	assert uf.components() == 5

	// Merge pairs into larger sets from both sides.
	assert uf.union(1, 2) == true
	assert uf.union(5, 4) == false
	assert uf.union(5, 6) == true
	assert uf.union(7, 8) == true
	assert uf.union(0, 9) == true
	assert uf.components() == 1

	for i in 0 .. 10 {
		for j in 0 .. 10 {
			assert uf.connected(i, j) == true
		}
	}
}

fn test_union_find_string_and_int_keys() {
	mut ints := new_union_find[int]()
	ints.union(10, 20)
	ints.union(20, 30)
	ints.union(40, 50)
	assert ints.connected(10, 30) == true
	assert ints.connected(10, 40) == false
	assert ints.components() == 2
	assert ints.len() == 5

	mut strings := new_union_find[string]()
	strings.union('red', 'green')
	strings.union('blue', 'yellow')
	assert strings.connected('red', 'green') == true
	assert strings.connected('blue', 'yellow') == true
	assert strings.connected('red', 'yellow') == false
	assert strings.find('red') or { '' } == strings.find('green') or { '' }
	assert strings.components() == 2
}

fn test_union_find_clear() {
	mut uf := new_union_find[string]()
	uf.union('a', 'b')
	uf.union('b', 'c')
	assert uf.len() == 3
	assert uf.components() == 1

	uf.clear()
	assert uf.len() == 0
	assert uf.is_empty() == true
	assert uf.components() == 0
	assert uf.contains('a') == false
	assert uf.find('a') == none

	// The structure remains usable after clear.
	uf.union('a', 'b')
	assert uf.len() == 2
	assert uf.components() == 1
	assert uf.connected('a', 'b') == true
}

fn test_union_find_many_elements_and_path_compression() {
	mut uf := new_union_find[int]()
	for i in 0 .. 1000 {
		uf.add(i)
	}
	assert uf.len() == 1000
	assert uf.components() == 1000

	// Union adjacent elements to exercise both union-by-size choices.
	for i in 0 .. 999 {
		assert uf.union(i, i + 1) == true
	}
	assert uf.components() == 1
	for i in 0 .. 1000 {
		assert uf.connected(0, i) == true
		assert (uf.find(i) or { -1 }) == (uf.find(0) or { -2 })
	}

	// Repeated finds keep working and do not change the number of components.
	for i in 0 .. 1000 {
		assert uf.connected(i, 999) == true
	}
	assert uf.components() == 1
	assert uf.len() == 1000
}

fn test_union_find_path_compression() {
	mut uf := new_union_find[int]()
	for i in 0 .. 4 {
		uf.add(i)
	}
	// Build a deep chain directly so the next find has to compress it.
	uf.parent[1] = 0
	uf.parent[2] = 1
	uf.parent[3] = 2
	assert uf.find(3) or { -1 } == 0
	assert uf.parent[3] == 0
	assert uf.parent[2] == 0
	assert uf.parent[1] == 0
	assert uf.components() == 1
}

fn test_union_find_union_by_size_keeps_find_consistent() {
	mut uf := new_union_find[int]()
	for i in 0 .. 64 {
		uf.add(i)
	}
	// Build balanced pairs, then merge larger sets in both directions.
	for step in [1, 2, 4, 8, 16, 32] {
		for i := 0; i < 64; i += step * 2 {
			uf.union(i, i + step)
		}
	}
	assert uf.components() == 1
	for i in 0 .. 64 {
		assert (uf.find(i) or { -1 }) == (uf.find(0) or { -2 })
	}
}

fn test_union_find_deterministic_random_partition() {
	mut seed := 12345
	mut uf := new_union_find[int]()
	// Naive reference: labels[i] is the current component of element i.
	mut labels := []int{len: 32, init: index}
	for i in 0 .. 32 {
		uf.add(i)
	}
	for _ in 0 .. 500 {
		seed = (seed * 17 + 13) % 1000003
		a := seed % 32
		b := (seed >> 5) % 32
		was_connected := labels[a] == labels[b]
		merged := uf.union(a, b)
		assert merged == !was_connected
		if !was_connected {
			old_label := labels[b]
			new_label := labels[a]
			for i in 0 .. labels.len {
				if labels[i] == old_label {
					labels[i] = new_label
				}
			}
		}
	}
	assert uf.len() == 32
	mut seen := map[int]bool{}
	mut expected_components := 0
	for label in labels {
		if label !in seen {
			seen[label] = true
			expected_components++
		}
	}
	assert uf.components() == expected_components
	for a in 0 .. 32 {
		for b in 0 .. 32 {
			assert uf.connected(a, b) == (labels[a] == labels[b])
		}
	}
}

fn test_union_find_floating_point_keys_match_map_identity() {
	mut uf := new_union_find[f64]()
	nan := math.nan()
	uf.add(nan)
	uf.add(nan)
	assert uf.components() == 1
	assert uf.connected(nan, nan)
	assert math.is_nan(uf.find(nan) or { panic('missing NaN') })
	assert !uf.union(nan, nan)
	negative_zero := math.f64_from_bits(u64(1) << 63)
	uf.add(negative_zero)
	uf.add(0.0)
	assert uf.components() == 3
	assert !uf.connected(negative_zero, 0.0)
	assert uf.union(nan, negative_zero)
	assert uf.connected(negative_zero, nan)
	assert !uf.connected(0.0, nan)
	assert uf.union(0.0, negative_zero)
	assert uf.components() == 1
}
