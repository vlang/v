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

fn test_verdict_key_includes_the_execution_mode() {
	names := ['VTEST_NO_BATCH', 'VTEST_BATCH_SIZE', 'VTEST_MODULE_BATCH_SIZE', 'VTEST_NOCACHE',
		'VTEST_NO_SHARED_V3', 'VTEST_FAIL_FAST', 'VTEST_FAIL_FLAKY', 'VTEST_MAX_COMPILATION_RETRIES',
		'VTEST_BATCH_MEMORY_LIMIT', 'CI', 'GITHUB_ACTIONS']
	mut saved := map[string]string{}
	for name in names {
		if value := os.getenv_opt(name) {
			saved[name] = value
		}
		os.unsetenv(name)
	}
	root := temp_root('verdict_env')
	defer {
		for name in names {
			if name in saved {
				os.setenv(name, saved[name], true)
			} else {
				os.unsetenv(name)
			}
		}
		os.rmdir_all(root) or {}
	}
	a := os.join_path(root, 'a.v')
	os.write_file(a, 'const a = 1\n')!
	ctx := VerdictContext{
		vexe:      'v'
		version:   'test'
		timeout_s: default_test_timeout_s
	}
	base := verdict_key(ctx, a, [a])!
	for setting in ['VTEST_NO_BATCH=1', 'VTEST_BATCH_SIZE=1', 'VTEST_MODULE_BATCH_SIZE=1',
		'VTEST_NOCACHE=1', 'VTEST_NO_SHARED_V3=1'] {
		name, value := setting.split_once('=') or { panic(setting) }
		os.setenv(name, value, true)
		assert verdict_key(ctx, a, [a])! != base, '${setting} is missing from the verdict key'
		os.unsetenv(name)
	}
	// Other spellings of the defaults, and settings that cannot invalidate a pass.
	for setting in ['VTEST_NO_BATCH=', 'VTEST_NO_BATCH=0', 'VTEST_BATCH_SIZE=',
		'VTEST_MODULE_BATCH_SIZE=${default_test_module_batch_size}', 'VTEST_NOCACHE=0',
		'VTEST_NO_SHARED_V3=0', 'VTEST_FAIL_FAST=1', 'VTEST_FAIL_FLAKY=1',
		'VTEST_MAX_COMPILATION_RETRIES=1', 'VTEST_BATCH_MEMORY_LIMIT=1', 'CI=1', 'GITHUB_ACTIONS=1'] {
		name, value := setting.split_once('=') or { panic(setting) }
		os.setenv(name, value, true)
		assert verdict_key(ctx, a, [a])! == base, '${setting} changes the verdict key'
		os.unsetenv(name)
	}
	assert verdict_key(VerdictContext{ ...ctx, timeout_s: 1 }, a, [a])! != base
	assert verdict_key(VerdictContext{ ...ctx, retry_timeouts: true }, a, [a])! != base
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
	cache := new_verdict_cache(cache_dir, false)
	input := cache.prepare(ctx, a, [a])!
	assert !cache.hit(input)
	cache.store(ctx, input)!
	assert cache.hit(input)
	refreshed := new_verdict_cache(cache_dir, true)
	refresh_input := refreshed.prepare(ctx, a, [a])!
	assert !refreshed.hit(refresh_input)
	// A failed refresh calls no store. The next run must execute this test.
	assert !cache.hit(cache.prepare(ctx, a, [a])!)
	refreshed.store(ctx, refresh_input)!
	assert cache.hit(input)
	os.write_file(a, 'const a = 2\n')!
	assert !cache.hit(cache.prepare(ctx, a, [a])!)
}

fn test_verdict_cache_rejects_edits_during_a_run_and_unreadable_inputs() {
	root := temp_root('verdict_edits')
	defer { os.rmdir_all(root) or {} }
	a := os.join_path(root, 'a.v')
	b := os.join_path(root, 'b.v')
	os.write_file(a, 'const a = 1\n')!
	os.write_file(b, 'const b = 1\n')!
	ctx := VerdictContext{
		vexe:    'v'
		version: 'test'
	}
	cache := new_verdict_cache(os.join_path(root, 'cache'), false)
	input := cache.prepare(ctx, a, [a, b])!
	os.write_file(b, 'const b = 2\n')!
	cache.store(ctx, input)!
	assert !cache.hit(input)
	assert !cache.hit(cache.prepare(ctx, a, [a, b])!)
	os.rm(b)!
	mut failed := false
	cache.store(ctx, input) or { failed = true }
	assert failed
	assert !cache.hit(input)
	if _ := cache.prepare(ctx, a, [a, b]) {
		assert false, 'missing dependency was accepted'
	}
	os.rm(a)!
	if _ := cache.prepare(ctx, a, [a]) {
		assert false, 'missing test file was accepted'
	}
}

fn test_verdict_cache_requires_exactly_one_matching_record() {
	root := temp_root('verdict_record')
	defer { os.rmdir_all(root) or {} }
	a := os.join_path(root, 'a.v')
	os.write_file(a, 'const a = 1\n')!
	ctx := VerdictContext{
		vexe:    'v'
		version: 'test'
	}
	cache := new_verdict_cache(os.join_path(root, 'cache'), false)
	input := cache.prepare(ctx, a, [a])!
	cache.store(ctx, input)!
	path := os.join_path(cache.dir, '${input.key}.verdict')
	valid := os.read_file(path)!
	for bad in [
		valid.replace(input.key, 'other'),
		valid.replace(path_key(a), 'other.v'),
		valid.replace('verdict pass', 'verdict fail'),
		valid.replace('created ', 'created bogus'),
		valid.all_before('created '),
		valid + valid,
		valid + 'extra\n',
		'vtest-verdict-v1\nverdict pass\n',
	] {
		os.write_file(path, bad)!
		assert !cache.hit(input), bad
	}
}
