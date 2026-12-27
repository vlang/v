struct CountedProbe {
	id    int
	calls &int
}

fn (a CountedProbe) == (b CountedProbe) bool {
	unsafe {
		*a.calls = *a.calls + 1
	}
	return a.id == b.id
}

fn test_array_search_stops_at_first_match() {
	mut hits := 0
	calls := &hits
	needle := CountedProbe{3, calls}
	arr := [CountedProbe{1, calls}, CountedProbe{2, calls}, CountedProbe{3, calls},
		CountedProbe{4, calls}]
	assert needle in arr
	assert hits == 3
	hits = 0
	assert arr.contains(needle)
	assert hits == 3
	hits = 0
	assert arr.index(needle) == 2
	assert hits == 3
	hits = 0
	assert arr.last_index(needle) == 2
	assert hits == 2
	hits = 0
	assert CountedProbe{9, calls} !in arr
	assert hits == 4
}

fn test_fixed_array_search_stops_at_first_match() {
	mut hits := 0
	calls := &hits
	needle := CountedProbe{3, calls}
	fixed := [CountedProbe{1, calls}, CountedProbe{2, calls}, CountedProbe{3, calls},
		CountedProbe{4, calls}]
	assert needle in fixed
	assert hits == 3
	hits = 0
	assert fixed.index(needle) == 2
	assert hits == 3
	hits = 0
	assert fixed.last_index(needle) == 2
	assert hits == 2
}
