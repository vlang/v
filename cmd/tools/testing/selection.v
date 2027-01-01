module testing

import os

// path_key normalizes a path for set membership: absolute, normalized
// separators, and case-insensitive on Windows.
fn path_key(path string) string {
	normalized := os.norm_path(os.abs_path(path))
	return if os.user_os() == 'windows' { normalized.to_lower() } else { normalized }
}

// unique_paths keeps the first spelling of each path, comparing path keys.
fn unique_paths(paths []string) []string {
	mut seen := map[string]bool{}
	mut out := []string{cap: paths.len}
	for path in paths {
		key := path_key(path)
		if seen[key] {
			continue
		}
		seen[key] = true
		out << path
	}
	return out
}

// changed_files returns the absolute paths changed since `base` in the Git
// repository containing the working directory. It covers the committed range,
// the index and working tree, and untracked files. An empty base means HEAD.
pub fn changed_files(base string) ![]string {
	root_result := os.exec_opt(['git', 'rev-parse', '--show-toplevel'])!
	if root_result.exit_code != 0 {
		return error('not inside a Git repository')
	}
	root := root_result.output.trim_right('\r\n')
	if root.len == 0 {
		return error('git rev-parse returned no repository root')
	}
	ref := if base == '' { 'HEAD' } else { base }
	mut commands := [][]string{}
	// Ask Git for raw paths relative to the root, even when the caller is
	// in a subdirectory. A rename must include the path that disappeared.
	commands << ['git', '-C', root, 'diff', '--name-only', '--no-renames', '-z', '--end-of-options',
		'${ref}...HEAD', '--']
	commands << ['git', '-C', root, 'diff', '--name-only', '--no-renames', '-z', 'HEAD', '--']
	commands << ['git', '-C', root, 'ls-files', '-z', '--others', '--exclude-standard']
	mut changed := []string{}
	for command in commands {
		result := os.exec_opt(command)!
		if result.exit_code != 0 {
			return error(result.output.trim_space())
		}
		for relative in result.output.split('\x00') {
			if relative == '' {
				continue
			}
			changed << os.join_path(root, relative)
		}
	}
	return unique_paths(changed)
}

// dependency_files returns every source file the compiler parses for
// `test_file` with `vargs`, via `v -print-v-files`.
pub fn dependency_files(vexe string, vargs []string, test_file string) ![]string {
	mut command := [vexe, '-print-v-files']
	command << vargs
	command << test_file
	result := os.exec_opt(command)!
	if result.exit_code != 0 {
		return error(result.output.trim_space())
	}
	mut files := []string{}
	for line in result.output.split_into_lines() {
		path := line.trim_space()
		if path != '' {
			files << path
		}
	}
	return files
}

// ConeLookup supplies the dependency cone of one test file.
pub interface ConeLookup {
mut:
	cone_for(file string) ![]string
}

struct ConeResult {
	files []string
	err   string
}

// ConeCache computes each test file's dependency cone at most once, so that
// affected-test selection and verdict caching share one `-print-v-files` call.
// A failed cone is cached too: selection keeps the test (fail open), while the
// verdict cache cannot reuse or store a pass for it (fail closed).
pub struct ConeCache {
	vexe  string
	vargs []string
	// cone_fn overrides dependency_files when injecting cones in tests.
	cone_fn fn (string) ![]string = unsafe { nil }
mut:
	cones map[string]ConeResult
}

// new_cone_cache returns a cone cache backed by `vexe` and `vargs`.
pub fn new_cone_cache(vexe string, vargs []string) ConeCache {
	return ConeCache{
		vexe:  vexe
		vargs: vargs
	}
}

pub fn (mut c ConeCache) cone_for(file string) ![]string {
	key := path_key(file)
	if cached := c.cones[key] {
		if cached.err != '' {
			return error(cached.err)
		}
		return cached.files
	}
	files := if isnil(c.cone_fn) {
		dependency_files(c.vexe, c.vargs, file) or {
			c.put(file, ConeResult{ err: err.msg() })
			return error(err.msg())
		}
	} else {
		c.cone_fn(file) or {
			c.put(file, ConeResult{ err: err.msg() })
			return error(err.msg())
		}
	}
	c.put(file, ConeResult{ files: files })
	return files
}

// put stores a cone or its error under `file`'s normalized key.
pub fn (mut c ConeCache) put(file string, result ConeResult) {
	c.cones[path_key(file)] = result
}

// cone_worker_count bounds parallel cone computation by `pending` and `vjobs`
// (`0` uses a conservative default so a session does not spawn a compiler
// process for every CPU while other workers are already running).
pub fn cone_worker_count(pending int, vjobs int) int {
	if pending < 2 {
		return pending
	}
	limit := if vjobs > 0 { vjobs } else { 4 }
	if limit < pending {
		return limit
	}
	return pending
}

struct ConeWork {
	file   string
	result ConeResult
}

// cone_worker drains `jobs` and returns its own result slice. Each worker owns
// its slice, and only the caller merges them into the ConeCache.
fn cone_worker(jobs chan string, vexe string, vargs []string) []ConeWork {
	mut out := []ConeWork{}
	for {
		file := <-jobs or { break }
		result := if files := dependency_files(vexe, vargs, file) {
			ConeResult{ files: files }
		} else {
			ConeResult{ err: err.msg() }
		}
		out << ConeWork{
			file:   file
			result: result
		}
	}
	return out
}

// prefetch computes the cones of `files` with up to `workers` parallel compiler
// processes and stores them in the cache. Already cached cones are kept. A
// failed cone is cached too: selection stays fail-open while verdict reuse
// stays fail-closed.
pub fn (mut c ConeCache) prefetch(files []string, workers int) {
	mut pending := []string{}
	for file in files {
		if path_key(file) !in c.cones {
			pending << file
		}
	}
	nworkers := cone_worker_count(pending.len, workers)
	// Injected cone functions may capture non-thread-safe state, so only the
	// compiler-backed path uses parallel workers.
	if nworkers < 2 || !isnil(c.cone_fn) {
		for file in pending {
			c.cone_for(file) or {}
		}
		return
	}
	jobs := chan string{cap: pending.len}
	for file in pending {
		jobs <- file
	}
	jobs.close()
	mut threads := []thread []ConeWork{cap: nworkers}
	for _ in 0 .. nworkers {
		threads << spawn cone_worker(jobs, c.vexe, c.vargs)
	}
	for results in threads.wait() {
		for item in results {
			c.put(item.file, item.result)
		}
	}
}

// filter_changed keeps tests whose dependency cone, or the test file itself,
// intersects `changed`, reusing cones already cached.
pub fn (mut c ConeCache) filter_changed(files []string, changed []string) []string {
	return filter_changed_files_lookup(files, changed, &c)
}

// filter_changed_files keeps the test files whose dependency cone, or the test
// file itself, intersects `changed`. A cone that cannot be computed keeps the
// test: selection must fail open, never silently skip coverage.
pub fn filter_changed_files(files []string, changed []string, vexe string, vargs []string) []string {
	mut cache := new_cone_cache(vexe, vargs)
	return cache.filter_changed(files, changed)
}

struct ClosureConeLookup {
	cone_fn fn (string) ![]string = unsafe { nil }
}

fn (mut l ClosureConeLookup) cone_for(file string) ![]string {
	return l.cone_fn(file)
}

// filter_changed_files_with is filter_changed_files with an injectable cone
// function, so selection logic is testable without invoking the compiler.
pub fn filter_changed_files_with(files []string, changed []string, cone fn (string) ![]string) []string {
	mut lookup := ClosureConeLookup{ cone_fn: cone }
	return filter_changed_files_lookup(files, changed, &lookup)
}

fn filter_changed_files_lookup(files []string, changed []string,
	lookup &ConeLookup) []string {
	if changed.len == 0 {
		return files
	}
	mut changed_keys := map[string]bool{}
	mut removed_dirs := map[string]bool{}
	for path in changed {
		key := path_key(path)
		changed_keys[key] = true
		// Deleted sources no longer appear in the current dependency list.
		// Keep tests in, or importing, the affected module directory.
		if !os.exists(path) {
			removed_dirs[os.dir(key)] = true
		}
	}
	mut selected := []string{}
	for file in files {
		key := path_key(file)
		if changed_keys[key] || removed_dirs[os.dir(key)] {
			selected << file
			continue
		}
		deps := lookup.cone_for(file) or {
			selected << file
			continue
		}
		mut affected := false
		for dep in deps {
			dep_key := path_key(dep)
			if changed_keys[dep_key] || removed_dirs[os.dir(dep_key)] {
				affected = true
				break
			}
		}
		if affected {
			selected << file
		}
	}
	return selected
}
