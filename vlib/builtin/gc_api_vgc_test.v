// vtest vflags: -gc vgc
// vtest build: !race?
@[has_globals]
module builtin

import os

// Start a fresh collector for each case without changing the test process's environment.
fn testsuite_begin() {
	$if vgc ? {
		if os.args.len == 2 && os.args[1] == '--vgc-print-config' {
			println('${vgc_heap.gc_percent} ${vgc_heap.gc_min_heap} ${vgc_heap.next_gc}')
			exit(0)
		}
		if os.args.len == 2 && os.args[1] == '--vgc-api-config' {
			gc_set_percent(50)
			gc_set_min_heap(4194304)
			println('${vgc_heap.gc_percent} ${vgc_heap.gc_min_heap} ${vgc_heap.next_gc}')
			exit(0)
		}
	}
}

fn vgc_test_api_startup(arg string, settings map[string]string) string {
	mut env := os.environ()
	env.delete('VGC_PERCENT')
	env.delete('VGC_MIN_HEAP')
	for k, v in settings {
		env[k] = v
	}
	mut child := os.new_process(os.executable())
	child.set_args([arg])
	child.set_environment(env)
	child.set_redirect_stdio()
	child.wait()
	defer { child.close() }
	assert child.code == 0, child.stderr_slurp()
	return child.stdout_slurp().trim_space()
}

fn test_vgc_api_config_at_startup() {
	$if vgc ? {
		// The setters override the defaults. A call made before the first
		// collection also wins over the environment: vgc_init seeds the fields
		// once, and nothing reads the environment again afterwards.
		assert vgc_test_api_startup('--vgc-api-config', {}) == '50 4194304 4194304'
		assert vgc_test_api_startup('--vgc-api-config', {
			'VGC_PERCENT':  '25'
			'VGC_MIN_HEAP': '8388608'
		}) == '50 4194304 4194304'
		// Without the calls, the environment still applies.
		assert vgc_test_api_startup('--vgc-print-config', {
			'VGC_PERCENT':  '25'
			'VGC_MIN_HEAP': '8388608'
		}) == '25 8388608 8388608'
	}
}

fn test_vgc_set_percent_and_min_heap() {
	$if vgc ? {
		percent := vgc_heap.gc_percent
		min_heap := vgc_heap.gc_min_heap
		defer {
			vgc_set_percent(percent)
			vgc_set_min_heap(min_heap)
		}
		vgc_set_percent(42)
		assert vgc_heap.gc_percent == 42
		// A negative percent is invalid, as in the environment parse: ignored.
		vgc_set_percent(-1)
		assert vgc_heap.gc_percent == 42
		vgc_set_min_heap(12345)
		assert vgc_heap.gc_min_heap == 12345
		// The trigger is recomputed with the new values.
		marked := C.vgc_atomic_load_u64(&vgc_heap.heap_marked)
		assert C.vgc_atomic_load_u64(&vgc_heap.next_gc) == vgc_heap_goal(marked, 42, 12345)
	}
}
