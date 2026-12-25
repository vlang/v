// vtest vflags: -gc vgc
// vtest build: !race?
@[has_globals]
module builtin

import os

fn test_vgc_parse_u64() {
	$if vgc ? {
		assert vgc_parse_u64(c'0')? == 0
		assert vgc_parse_u64(c'007')? == 7
		assert vgc_parse_u64(c'18446744073709551615')? == max_u64
		assert vgc_parse_u64(c'') == none
		assert vgc_parse_u64(c'abc') == none
		assert vgc_parse_u64(c'12x') == none
		assert vgc_parse_u64(c'-1') == none
		assert vgc_parse_u64(c'+1') == none
		assert vgc_parse_u64(c' 12') == none
		assert vgc_parse_u64(c'12 ') == none
		assert vgc_parse_u64(c'256MB') == none
		assert vgc_parse_u64(c'18446744073709551616') == none
	}
}

// Start a fresh collector for each case without changing the test process's environment.
fn testsuite_begin() {
	$if vgc ? {
		if os.args.len == 2 && os.args[1] == '--vgc-print-config' {
			println('${vgc_heap.gc_percent} ${vgc_heap.gc_min_heap} ${vgc_heap.next_gc}')
			exit(0)
		}
	}
}

fn vgc_test_startup(settings map[string]string) string {
	mut env := os.environ()
	env.delete('VGC_PERCENT')
	env.delete('VGC_MIN_HEAP')
	for k, v in settings {
		env[k] = v
	}
	mut child := os.new_process(os.executable())
	child.set_args(['--vgc-print-config'])
	child.set_environment(env)
	child.set_redirect_stdio()
	child.wait()
	defer { child.close() }
	assert child.code == 0, child.stderr_slurp()
	return child.stdout_slurp().trim_space()
}

fn test_vgc_env_config_at_startup() {
	$if vgc ? {
		assert vgc_test_startup({}) == '100 268435456 268435456'
		assert vgc_test_startup({
			'VGC_PERCENT':  '50'
			'VGC_MIN_HEAP': '4194304'
		}) == '50 4194304 4194304'
		assert vgc_test_startup({
			'VGC_PERCENT':  '0'
			'VGC_MIN_HEAP': '-1'
		}) == '0 268435456 268435456'
		assert vgc_test_startup({
			'VGC_PERCENT': '2147483647'
		}) == '2147483647 268435456 268435456'
		assert vgc_test_startup({
			'VGC_PERCENT': '2147483648'
		}) == '100 268435456 268435456'
		assert vgc_test_startup({
			'VGC_PERCENT': '18446744073709551615'
		}) == '100 268435456 268435456'
		// A collection can already have changed next_gc when the floor is disabled.
		assert vgc_test_startup({
			'VGC_PERCENT':  'bad'
			'VGC_MIN_HEAP': '0'
		}).starts_with('100 0 ')
	}
}

fn test_vgc_heap_goal() {
	$if vgc ? {
		mib := u64(1024 * 1024)
		assert vgc_heap_goal(mib, 100, 256 * mib) == 256 * mib
		assert vgc_heap_goal(mib, 100, 4 * mib) == 4 * mib
		assert vgc_heap_goal(mib, 100, 0) == 2 * mib
		assert vgc_heap_goal(123, 50, 0) == 184
		assert vgc_heap_goal(max_u64, 0, 0) == max_u64
		// The product overflows u64 before division, but the goal still fits.
		assert vgc_heap_goal(10 * 1024 * mib + 37, int(max_i32), 0) == 230584312345982439
		assert vgc_heap_goal(max_u64 / 2 + 1, 100, 0) == max_u64
	}
}
