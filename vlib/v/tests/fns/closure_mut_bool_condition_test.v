fn test_mut_bool_capture_condition_reads_value() {
	mut first := true
	mut other := false
	f := fn [mut first, mut other] () {
		if first {
			first = false
			other = true
		}
		assert !first
		assert first == false
		assert !(first && other)
		assert !first || other
		for first {
			assert false
		}
	}
	f()
	f()
	assert first
}
