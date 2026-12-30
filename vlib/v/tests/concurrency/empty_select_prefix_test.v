fn test_empty_select_and_adjacent_prefixes() {
	x := 4
	// vfmt off
	assert - -x == 4
	assert + +x == 4
	// vfmt on
	mut reached := false
	select {
		else {
			reached = true
		}
	}
	assert reached
	if !reached {
		select {
		}
	}
}
