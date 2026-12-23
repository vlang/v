module testing

import crypto.sha256
import os
import time

// VerdictContext identifies one test invocation for the verdict cache. The
// compiler path, its version and the compilation arguments are part of every
// key, so a different compiler or flag set can never reuse a verdict.
pub struct VerdictContext {
pub:
	vexe    string
	vargs   []string
	version string
}

// new_verdict_context captures the compiler identity once per session.
pub fn new_verdict_context(vexe string, vargs []string) VerdictContext {
	version := os.exec_opt([vexe, 'version']) or { os.Result{} }
	return VerdictContext{
		vexe:    os.real_path(vexe)
		vargs:   vargs
		version: version.output.trim_space()
	}
}

// VerdictCache stores passing verdicts for test files, keyed by their complete
// dependency cone. Only passes are stored; a failure always reruns.
pub struct VerdictCache {
pub:
	dir     string
	refresh bool
}

// new_verdict_cache returns a cache rooted at `dir`. `refresh` ignores existing
// entries while still writing new ones.
pub fn new_verdict_cache(dir string, refresh bool) VerdictCache {
	return VerdictCache{
		dir:     dir
		refresh: refresh
	}
}

// hit reports whether a passing verdict for `test_file` with `cone` is stored.
// Any unreadable or malformed entry is a miss, never a silent pass.
pub fn (c &VerdictCache) hit(ctx VerdictContext, test_file string, cone []string) bool {
	if c.refresh {
		return false
	}
	key := verdict_key(ctx, test_file, cone) or { return false }
	path := os.join_path(c.dir, '${key}.verdict')
	if !os.is_file(path) {
		return false
	}
	text := os.read_file(path) or { return false }
	return text.starts_with('vtest-verdict-v1\n') && text.contains('\nverdict pass\n')
}

// store records a passing verdict. The write is atomic: a later reader sees
// either the old entry or the complete new one.
pub fn (c &VerdictCache) store(ctx VerdictContext, test_file string, cone []string) ! {
	key := verdict_key(ctx, test_file, cone)!
	os.mkdir_all(c.dir)!
	body := 'vtest-verdict-v1\nkey ${key}\ntest ${path_key(test_file)}\nverdict pass\ncreated ${time.now().unix()}\n'
	tmp := os.join_path(c.dir, '.${key}.${os.getpid()}.tmp')
	os.write_file(tmp, body)!
	defer {
		os.rm(tmp) or {}
	}
	replace_record(tmp, os.join_path(c.dir, '${key}.verdict'))!
}

// verdict_key hashes everything that can change the outcome of one test file:
// compiler identity, flags, environment switches, the test source, every file
// in its dependency cone, and the source listing of each cone directory (so a
// newly added module file invalidates the entry).
fn verdict_key(ctx VerdictContext, test_file string, cone []string) !string {
	mut lines := []string{}
	lines << 'vtest-verdict-v1'
	lines << 'compiler ${ctx.vexe} ${ctx.version}'
	lines << 'vargs ${ctx.vargs.join('\x1f')}'
	lines << 'vflags ${os.getenv('VFLAGS')}'
	lines << 'only ${os.getenv('VTEST_ONLY_FN')}'
	lines << 'salt ${os.getenv('VTEST_CACHE_SALT')}'
	test_abs := os.abs_path(test_file)
	lines << 'test ${path_key(test_abs)} ${file_digest(test_abs) or { 'missing' }}'
	mut deps := cone.clone()
	deps.sort()
	mut dirs := map[string]bool{}
	for dep in deps {
		dep_abs := os.abs_path(dep)
		lines << 'dep ${path_key(dep_abs)} ${file_digest(dep_abs) or { 'missing' }}'
		dirs[os.dir(dep_abs)] = true
	}
	mut dir_names := dirs.keys()
	dir_names.sort()
	for dir in dir_names {
		lines << 'dir ${path_key(dir)} ${source_listing_digest(dir)}'
	}
	return sha256.hexhash(lines.join('\n'))
}

fn file_digest(path string) !string {
	return sha256.hexhash(os.read_file(path)!)
}

// source_listing_digest hashes only V source names. Build products, markers and
// other transient files in the same directory must not invalidate a verdict.
fn source_listing_digest(dir string) string {
	entries := os.ls(dir) or { return 'missing' }
	mut sources := entries.filter(it.ends_with('.v'))
	sources.sort()
	return sha256.hexhash(sources.join('\n'))
}
