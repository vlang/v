module testing

import os

fn temp_root(name string) string {
	root := os.join_path(os.temp_dir(), '${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

fn test_verdict_key_is_deterministic_and_order_independent() {
	root := temp_root('verdict_key')
	defer {
		os.rmdir_all(root) or {}
	}
	a := os.join_path(root, 'a.v')
	b := os.join_path(root, 'b.v')
	os.write_file(a, 'const a = 1\n')!
	os.write_file(b, 'const b = 1\n')!
	ctx := VerdictContext{
		vexe:    'v'
		vargs:   ['-gc', 'none']
		version: 'test'
	}
	k1 := verdict_key(ctx, a, [a, b])!
	k2 := verdict_key(ctx, a, [b, a])!
	assert k1 == k2
	os.write_file(b, 'const b = 2\n')!
	assert verdict_key(ctx, a, [a, b])! != k1
}

fn test_verdict_key_detects_a_new_source_file_in_a_cone_dir() {
	root := temp_root('verdict_listing')
	defer {
		os.rmdir_all(root) or {}
	}
	a := os.join_path(root, 'a.v')
	os.write_file(a, 'const a = 1\n')!
	ctx := VerdictContext{
		vexe:    'v'
		version: 'test'
	}
	before := verdict_key(ctx, a, [a])!
	os.write_file(os.join_path(root, 'new.v'), 'const n = 1\n')!
	assert verdict_key(ctx, a, [a])! != before
	// Transient non-source files must not invalidate a verdict.
	after := verdict_key(ctx, a, [a])!
	os.write_file(os.join_path(root, 'a_test.exe'), '')!
	assert verdict_key(ctx, a, [a])! == after
}

fn test_verdict_cache_round_trip_and_refresh() {
	root := temp_root('verdict_cache')
	defer {
		os.rmdir_all(root) or {}
	}
	a := os.join_path(root, 'a.v')
	os.write_file(a, 'const a = 1\n')!
	ctx := VerdictContext{
		vexe:    'v'
		version: 'test'
	}
	cache_dir := os.join_path(root, 'cache')
	mut cache := new_verdict_cache(cache_dir, false)
	assert !cache.hit(ctx, a, [a])
	cache.store(ctx, a, [a])!
	assert cache.hit(ctx, a, [a])
	mut refreshed := new_verdict_cache(cache_dir, true)
	assert !refreshed.hit(ctx, a, [a])
	os.write_file(a, 'const a = 2\n')!
	assert !cache.hit(ctx, a, [a])
}
