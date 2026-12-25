module ssa

fn test_register_scan_releases_slots_and_evicts_low_use_intervals() {
	mut scan := new_register_scan(2)
	a, _ := scan.allocate(1, 0, 7, 1)
	b, _ := scan.allocate(2, 0, 4, 1)
	assert a != b
	c, victim := scan.allocate(3, 1, 5, 1)
	assert victim == 1
	assert c == a
	d, none_evicted := scan.allocate(4, 2, 6, 1)
	assert d == -1
	assert none_evicted == -1
	e, expired := scan.allocate(5, 4, 8, 2)
	assert e == b
	assert expired == -1
}

fn test_live_range_end_covers_nested_and_disjoint_loops() {
	edges := [LiveRange{ start: 4, end: 7 }, LiveRange{ start: 2, end: 9 },
		LiveRange{ start: 10, end: 12 }]
	assert live_range_end(0, 4, edges) == 9
	assert live_range_end(3, 4, edges) == 7
	assert live_range_end(4, 5, edges) == 5
	assert live_range_end(1, 1, edges) == 1
}
