// vtest vflags: -gc vgc
// vtest build: !race?
@[has_globals]
module builtin

// The vgc collector reads two tunables from the environment at startup
// (vgc_apply_env_config in vgc_d_vgc.c.v): VGC_PERCENT lands on
// vgc_heap.gc_percent, VGC_MIN_HEAP on vgc_heap.gc_min_heap, and
// vgc_update_trigger clamps every heap goal to at least gc_min_heap.
// These tests pin the parser, the defaults, and the clamp.

// vgc_test_parse unwraps a parse that must succeed; a none fails the test.
fn vgc_test_parse(s &u8) u64 {
	return vgc_parse_u64(s) or { panic('vgc_parse_u64 rejected a valid value') }
}

fn test_vgc_parse_u64_accepts_plain_non_negative_integers() {
	$if vgc ? {
		assert vgc_test_parse(unsafe { &u8(c'0') }) == 0
		assert vgc_test_parse(unsafe { &u8(c'7') }) == 7
		assert vgc_test_parse(unsafe { &u8(c'100') }) == 100
		assert vgc_test_parse(unsafe { &u8(c'268435456') }) == 268435456
		assert vgc_test_parse(unsafe { &u8(c'18446744073709551615') }) == max_u64
	}
}

fn test_vgc_parse_u64_rejects_anything_else() {
	$if vgc ? {
		assert vgc_parse_u64(unsafe { nil }) == none
		assert vgc_parse_u64(unsafe { &u8(c'') }) == none
		assert vgc_parse_u64(unsafe { &u8(c'abc') }) == none
		assert vgc_parse_u64(unsafe { &u8(c'12x') }) == none
		assert vgc_parse_u64(unsafe { &u8(c'-1') }) == none
		assert vgc_parse_u64(unsafe { &u8(c'+1') }) == none
		assert vgc_parse_u64(unsafe { &u8(c' 12') }) == none
		assert vgc_parse_u64(unsafe { &u8(c'12 ') }) == none
		assert vgc_parse_u64(unsafe { &u8(c'256MB') }) == none
		// One past max_u64 overflows, so it is ignored like any other garbage.
		assert vgc_parse_u64(unsafe { &u8(c'18446744073709551616') }) == none
	}
}

fn test_vgc_env_config_defaults_when_the_variables_are_unset() {
	$if vgc ? {
		// Only meaningful in an environment without the variables; CI does
		// not set them. When one is set, vgc_init has already applied it,
		// which the parser and trigger tests cover instead.
		if C.getenv(c'VGC_PERCENT') != unsafe { nil } || C.getenv(c'VGC_MIN_HEAP') != unsafe { nil } {
			return
		}
		assert vgc_heap.gc_percent == 100
		assert vgc_heap.gc_min_heap == 256 * 1024 * 1024
	}
}

fn test_vgc_update_trigger_clamps_the_goal_to_gc_min_heap() {
	$if vgc ? {
		saved_percent := vgc_heap.gc_percent
		saved_min_heap := vgc_heap.gc_min_heap
		saved_next_gc := vgc_heap.next_gc
		saved_marked := vgc_heap.heap_marked
		gc_disable()
		// A 1 MB live heap: at 100 percent the raw goal is 2 MB.
		vgc_heap.heap_marked = 1024 * 1024
		vgc_heap.gc_percent = 100
		// The default floor wins, exactly as the hard-coded 256 MB did.
		vgc_heap.gc_min_heap = 256 * 1024 * 1024
		vgc_update_trigger()
		assert vgc_heap.next_gc == 256 * 1024 * 1024
		// A smaller configured floor replaces it.
		vgc_heap.gc_min_heap = 4 * 1024 * 1024
		vgc_update_trigger()
		assert vgc_heap.next_gc == 4 * 1024 * 1024
		// A floor of 0 turns the clamp off: the raw goal stands.
		vgc_heap.gc_min_heap = 0
		vgc_update_trigger()
		assert vgc_heap.next_gc == 2 * 1024 * 1024
		// The percent scales the raw goal when no floor interferes.
		vgc_heap.gc_percent = 50
		vgc_update_trigger()
		assert vgc_heap.next_gc == 1024 * 1024 + 512 * 1024
		vgc_heap.gc_percent = saved_percent
		vgc_heap.gc_min_heap = saved_min_heap
		vgc_heap.next_gc = saved_next_gc
		vgc_heap.heap_marked = saved_marked
		gc_enable()
	}
}
