// vtest vflags: -gc vgc -d vgc_phase_stats
// vtest build: !race?
// With -d vgc_phase_stats every collection prints its phase times. The collecting thread must not
// allocate for that: it would wait for the collection that it runs.

fn test_collections_that_print_their_phase_times_finish() {
	for i in 0 .. 3 {
		s := 'live ${i}'
		gc_collect()
		assert s == 'live ${i}'
	}
	assert vgc_mark_stats().gc_cycles >= 3
}
