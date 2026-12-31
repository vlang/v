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
		if os.args.len == 2 && os.args[1] == '--vgc-api-concurrent' {
			mut threads := []thread bool{}
			for worker in 0 .. 4 {
				threads << spawn vgc_api_update_settings(worker)
			}
			for _ in 0 .. 8 {
				gc_collect()
			}
			for ok in threads.wait() {
				if !ok {
					exit(1)
				}
			}
			gc_collect()
			if !vgc_api_trigger_matches_settings() {
				exit(1)
			}
			println('ok')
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
		floor := vgc_heap.gc_floor
		pinned := vgc_heap.gc_floor_pinned
		defer {
			vgc_lock_settings()
			vgc_heap.gc_percent = percent
			vgc_heap.gc_min_heap = min_heap
			vgc_heap.gc_floor = floor
			vgc_heap.gc_floor_pinned = pinned
			vgc_publish_trigger(C.vgc_atomic_load_u64(&vgc_heap.heap_marked))
			C.vgc_mutex_unlock(&vgc_heap.cache_lock)
		}
		gc_set_percent(42)
		assert vgc_heap.gc_floor == floor
		assert vgc_heap.gc_floor_pinned == pinned
		assert vgc_heap.gc_percent == 42
		// A negative percent is invalid, as in the environment parse: ignored.
		gc_set_percent(-1)
		assert vgc_heap.gc_percent == 42
		gc_set_min_heap(12345)
		gc_collect()
		assert vgc_heap.gc_floor_pinned
		assert vgc_heap.gc_floor == 12345
		assert vgc_heap.gc_min_heap == 12345
		// The trigger is recomputed with the new values.
		marked := C.vgc_atomic_load_u64(&vgc_heap.heap_marked)
		assert C.vgc_atomic_load_u64(&vgc_heap.next_gc) == vgc_heap_goal(marked, 42, 12345)
	}
}

// Check one consistent snapshot while setters and collections compete for the lock.
fn vgc_api_trigger_matches_settings() bool {
	$if vgc ? {
		vgc_lock_settings()
		marked := C.vgc_atomic_load_u64(&vgc_heap.heap_marked)
		goal := vgc_heap_goal(marked, vgc_heap.gc_percent, vgc_heap.gc_min_heap)
		ok := vgc_heap.gc_floor_pinned && vgc_heap.gc_floor == vgc_heap.gc_min_heap
			&& C.vgc_atomic_load_u64(&vgc_heap.next_gc) == goal
		C.vgc_mutex_unlock(&vgc_heap.cache_lock)
		return ok
	} $else {
		return true
	}
}

fn vgc_api_update_settings(worker int) bool {
	for i in 0 .. 256 {
		gc_set_min_heap(u64(worker + 1) * 1024 * 1024 + u64(i))
		gc_set_percent(10 + worker + i)
		if !vgc_api_trigger_matches_settings() {
			return false
		}
	}
	return true
}

fn test_vgc_concurrent_setters_and_collections() {
	$if vgc ? {
		assert vgc_test_api_startup('--vgc-api-concurrent', {}) == 'ok'
	}
}
