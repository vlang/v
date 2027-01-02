module testing

import crypto.sha256
import os
import time

// VerdictContext identifies one test invocation for the verdict cache. The
// compiler path, its version, the compilation arguments and the timeout settings
// are part of every key, so a different compiler, flag set or limit can never
// reuse a verdict.
pub struct VerdictContext {
pub:
	vexe           string
	vargs          []string
	version        string
	timeout_s      int  // the resolved limit of one test run; 0 means no limit
	retry_timeouts bool // whether a test that timed out could pass on a retry
}

// new_verdict_context captures the compiler identity and the timeout settings of `ts`
// once per session, after its options are applied.
pub fn new_verdict_context(ts &TestSession, vargs []string) VerdictContext {
	version := os.exec_opt([ts.vexe, 'version']) or { os.Result{} }
	return VerdictContext{
		vexe:           os.real_path(ts.vexe)
		vargs:          vargs
		version:        version.output.trim_space()
		timeout_s:      ts.timeout_s
		retry_timeouts: ts.retry_timeouts
	}
}

// VerdictCache stores passing verdicts for test files, keyed by their complete
// dependency cone. Only passes are stored; a failure always reruns.
pub struct VerdictCache {
pub:
	dir       string
	refresh   bool
	read_only bool // a refresh ignores the stored verdicts, but does not remove them
}

// new_verdict_cache returns a cache rooted at `dir`. A refresh invalidates
// the selected verdicts before running their tests.
pub fn new_verdict_cache(dir string, refresh bool) VerdictCache {
	return VerdictCache{
		dir:     dir
		refresh: refresh
	}
}

// VerdictInput captures the inputs before the test runs.
pub struct VerdictInput {
pub:
	test_file string
	key       string
	cone      []string
}

// prepare computes the key once before selection. A refresh that fails or
// gets interrupted must not leave an earlier pass for this key.
pub fn (c &VerdictCache) prepare(ctx VerdictContext, test_file string, cone []string) !VerdictInput {
	key := verdict_key(ctx, test_file, cone)!
	if c.refresh && !c.read_only {
		path := os.join_path(c.dir, '${key}.verdict')
		if os.is_file(path) {
			os.rm(path)!
		}
	}
	return VerdictInput{
		test_file: test_file
		key:       key
		cone:      cone.clone()
	}
}

fn (input &VerdictInput) record(created i64) string {
	return 'vtest-verdict-v1\nkey ${input.key}\ntest ${path_key(input.test_file)}\nverdict pass\ncreated ${created}\n'
}

// hit accepts one complete record for exactly this key and test path.
pub fn (c &VerdictCache) hit(input VerdictInput) bool {
	if c.refresh {
		return false
	}
	text := os.read_file(os.join_path(c.dir, '${input.key}.verdict')) or { return false }
	lines := text.split('\n')
	if lines.len != 6 || !lines[4].starts_with('created ') {
		return false
	}
	created := lines[4].all_after('created ').i64()
	return created > 0 && text == input.record(created)
}

// store records a passing verdict only if every input still matches the
// pre-run key. A later reader sees the complete entry or no entry.
pub fn (c &VerdictCache) store(ctx VerdictContext, input VerdictInput) ! {
	key := verdict_key(ctx, input.test_file, input.cone)!
	if key != input.key {
		return
	}
	os.mkdir_all(c.dir)!
	body := input.record(time.now().unix())
	tmp := os.join_path(c.dir, '.${key}.${os.getpid()}.tmp')
	os.write_file(tmp, body)!
	defer {
		os.rm(tmp) or {}
	}
	replace_record(tmp, os.join_path(c.dir, '${key}.verdict'))!
}

// verdict_execution_mode returns the settings of the runner that change how a test
// program is built and run, as the runner resolves them and not as the environment
// spells them: a pass is stored for one mode only, and `VTEST_NO_BATCH=0` is the
// default mode. The timeout settings come from VerdictContext, since options set them too.
// Settings that only matter for failures (VTEST_FAIL_FAST, VTEST_FAIL_FLAKY, the limits of
// retried builds) are not here. What the test program itself reads from its environment
// is up to VTEST_CACHE_SALT.
fn verdict_execution_mode() []string {
	can_batch := os.getenv(test_batch_disable_env) in ['', '0']
	// Without batching, every binary holds one file.
	batch_size := if can_batch { int_max(1, test_batch_size()) } else { 1 }
	module_batch_size := if can_batch { int_max(1, test_module_batch_size()) } else { 1 }
	return [
		'batch ${batch_size} ${module_batch_size}',
		'nocache ${os.getenv('VTEST_NOCACHE') == '1'}',
		'shared_v3 ${os.getenv('VTEST_NO_SHARED_V3') != '1'}',
	]
}

// verdict_key hashes everything that can change the outcome of one test file:
// compiler identity, flags, environment switches, the test source, every file
// in its dependency cone, and the source listing of each cone directory (so a
// newly added module file invalidates the entry).
fn verdict_key(ctx VerdictContext, test_file string, cone []string) !string {
	if ctx.version == '' || cone.len == 0 {
		return error('incomplete test inputs')
	}
	mut lines := []string{}
	lines << 'vtest-verdict-v1'
	lines << 'compiler ${ctx.vexe} ${ctx.version}'
	lines << 'vargs ${ctx.vargs.join('\x1f')}'
	lines << 'vflags ${os.getenv('VFLAGS')}'
	lines << 'only ${os.getenv('VTEST_ONLY_FN')}'
	if seed := os.getenv_opt(test_seed_env) {
		lines << 'seed ${seed}'
	}
	lines << 'salt ${os.getenv('VTEST_CACHE_SALT')}'
	lines << 'timeout ${int_max(0, ctx.timeout_s)} retry ${ctx.retry_timeouts}'
	lines << verdict_execution_mode()
	test_abs := os.abs_path(test_file)
	lines << 'test ${path_key(test_abs)} ${file_digest(test_abs)!}'
	mut deps := cone.clone()
	deps.sort()
	mut dirs := map[string]bool{}
	dirs[os.dir(test_abs)] = true
	for dep in deps {
		dep_abs := os.abs_path(dep)
		lines << 'dep ${path_key(dep_abs)} ${file_digest(dep_abs)!}'
		dirs[os.dir(dep_abs)] = true
	}
	mut dir_names := dirs.keys()
	dir_names.sort()
	for dir in dir_names {
		lines << 'dir ${path_key(dir)} ${source_listing_digest(dir)!}'
	}
	return sha256.hexhash(lines.join('\n'))
}

fn file_digest(path string) !string {
	return sha256.hexhash(os.read_file(path)!)
}

// source_listing_digest hashes only V source names. Build products, markers and
// other transient files in the same directory must not invalidate a verdict.
fn source_listing_digest(dir string) !string {
	entries := os.ls(dir)!
	mut sources := entries.filter(it.ends_with('.v'))
	sources.sort()
	return sha256.hexhash(sources.join('\n'))
}
