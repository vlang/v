module cache

import time

// check_nosuspend_cache_api must stay callable from a @[nosuspend] context.
// It exercises the compiler-verified non-suspending cache entry points.
@[nosuspend]
fn check_nosuspend_cache_api() bool {
	_ := new_lru[string, int](2)
	clock := fn () i64 { return 10 }
	_ := new_ttl[string, int](time.second)
	_ := new_ttl_with_clock[string, int](time.second, clock)
	return true
}

fn test_nosuspend_cache_api() {
	assert check_nosuspend_cache_api()
	mut lru := new_lru[string, int](2)
	lru.put('a', 1)
	assert lru.len() == 1
}
