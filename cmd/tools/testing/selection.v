module testing

import os
import rand
import v.cmdexec

// path_key normalizes a path for set membership: absolute, normalized
// separators, and case-insensitive on Windows.
fn path_key(path string) string {
	normalized := os.norm_path(os.abs_path(path))
	return if os.user_os() == 'windows' { normalized.to_lower() } else { normalized }
}

// resolved_path_key is path_key of the file that `path` names after following symbolic links,
// as in the paths that the compiler prints. A missing file, such as a deleted source, is named
// through its nearest existing parent directory.
fn resolved_path_key(path string) string {
	full := if os.is_abs_path(path) { path } else { os.getwd() + os.path_separator + path }
	mut existing := full
	for !os.exists(existing) {
		parent := os.dir(existing)
		if parent == existing || parent == '.' {
			return path_key(path)
		}
		existing = parent
	}
	return path_key(os.real_path(existing) + os.path_separator + full[existing.len..])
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
	// Only this command reads the working tree contents, so only it can warn about
	// an LF->CRLF conversion, e.g. with core.autocrlf=true on Windows. V's os.exec
	// merges stderr into stdout, so the warning would corrupt the first path.
	// `-c core.safecrlf=false` disables the warning, not the conversion.
	commands << ['git', '-c', 'core.safecrlf=false', '-C', root, 'diff', '--name-only', '--no-renames',
		'-z', 'HEAD', '--']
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

// batch_dependency_files asks the compiler for the cones of all `files` in one
// `-print-v-files-manifest` invocation and returns them by path_key of the test file. Each
// cone is a superset of the exact `-print-v-files` cone. A file that the compiler gives no
// cone for is missing in the result; the caller has to ask for its exact cone. An error
// means that there is no answer for any file.
pub fn batch_dependency_files(vexe string, vargs []string, files []string) !map[string][]string {
	// A manifest has one path per line.
	inputs := files.filter(!it.contains_any('\r\n'))
	if inputs.len == 0 {
		return map[string][]string{}
	}
	manifest := os.join_path(os.vtmp_dir(), 'vtest_cones_${os.getpid()}_${rand.ulid()}.txt')
	os.write_file(manifest, inputs.join('\n') + '\n')!
	defer {
		os.rm(manifest) or {}
	}
	mut args := ['-print-v-files-manifest', manifest]
	args << vargs
	// Unlike os.exec_opt, this keeps the messages of the compiler on stderr out of the answer.
	result := cmdexec.run(vexe, args)
	if result.exit_code != 0 {
		return error(result.output.trim_space())
	}
	return parse_cone_batch(result.output, inputs)
}

// parse_cone_batch reads the output of `-print-v-files-manifest` for `inputs`. Lines that
// do not belong to the format are skipped, but an incomplete or inconsistent answer is an
// error: a cone must never lack files that the compiler listed.
fn parse_cone_batch(output string, inputs []string) !map[string][]string {
	mut paths := []string{}
	mut cones := map[string][]string{}
	mut answers := 0
	mut complete := false
	for line in output.split_into_lines() {
		keyword := line.all_before('\t')
		rest := line.all_after_first('\t')
		if keyword == 'file' {
			paths << rest
			continue
		}
		if keyword == 'end' {
			complete = rest == inputs.len.str()
			continue
		}
		if keyword !in ['cone', 'none'] {
			continue
		}
		answers++
		index := rest.all_before('\t').int() - 1
		if index < 0 || index >= inputs.len {
			return error('unexpected input in the cone list: `${line.limit(80)}`')
		}
		if keyword == 'none' {
			continue
		}
		mut cone := []string{}
		for number in rest.all_after_first('\t').split(' ') {
			id := number.int() - 1
			if id < 0 || id >= paths.len {
				return error('unexpected file in the cone list of `${inputs[index]}`')
			}
			cone << paths[id]
		}
		cones[path_key(inputs[index])] = cone
	}
	if !complete || answers != inputs.len {
		return error('the compiler printed an incomplete cone list')
	}
	return cones
}

// ConeCache computes each test file's dependency cone at most once, so that
// affected-test selection and verdict caching share one `-print-v-files` call.
// A failed cone is remembered as a failure: selection keeps the test (fail open),
// while the verdict cache neither reuses nor stores a pass for it (fail closed).
// Its cone function runs in several threads at once during a prefetch.
@[heap]
pub struct ConeCache {
	cone_fn fn (string) ![]string @[required]
mut:
	cones  map[string][]string
	failed map[string]IError
}

// new_cone_cache returns a cone cache backed by `vexe` and `vargs`.
pub fn new_cone_cache(vexe string, vargs []string) &ConeCache {
	return &ConeCache{
		cone_fn: fn [vexe, vargs] (file string) ![]string {
			return dependency_files(vexe, vargs, file)
		}
	}
}

// cone_for returns the dependency cone of `file`, or the error of its first computation.
pub fn (mut c ConeCache) cone_for(file string) ![]string {
	key := path_key(file)
	if failure := c.failed[key] {
		return failure
	}
	if cone := c.cones[key] {
		return cone
	}
	cone := c.cone_fn(file) or {
		c.failed[key] = err
		return err
	}
	c.cones[key] = cone
	return cone
}

// add_batch computes the cones of all `files` in one compiler invocation, see
// batch_dependency_files. A file without an answer keeps its own `-print-v-files` call.
pub fn (mut c ConeCache) add_batch(vexe string, vargs []string, files []string) ! {
	for key, cone in batch_dependency_files(vexe, vargs, files)! {
		c.cones[key] = cone
	}
}

// ConeAnswer is the cone of one file, or the error of its computation.
struct ConeAnswer {
	file    string
	cone    []string
	failure ?IError
}

// prefetch computes the unknown cones of `files` in parallel, for later cone_for calls. It
// starts as many compilers at once as the session starts tests, see test_runner_jobs.
pub fn (mut c ConeCache) prefetch(files []string) {
	pending := c.unknown_cones(files)
	if pending.len > 1 {
		c.prefetch_with(pending, test_runner_jobs(true))
	}
}

// unknown_cones returns the files that cone_for would have to compute a cone for.
fn (c &ConeCache) unknown_cones(files []string) []string {
	return unique_paths(files).filter(path_key(it) !in c.cones && path_key(it) !in c.failed)
}

// prefetch_with computes the cones of `pending` in `jobs` threads. Only the calling thread
// changes the cache. With one job, the cones are left to the cone_for calls.
fn (mut c ConeCache) prefetch_with(pending []string, jobs int) {
	workers := if jobs < pending.len { jobs } else { pending.len }
	if workers < 2 {
		return
	}
	queue := chan string{cap: pending.len}
	for file in pending {
		queue <- file
	}
	queue.close()
	mut threads := []thread []ConeAnswer{cap: workers}
	for _ in 0 .. workers {
		threads << spawn compute_cones(queue, c.cone_fn)
	}
	for answers in threads.wait() {
		for answer in answers {
			key := path_key(answer.file)
			if failure := answer.failure {
				c.failed[key] = failure
			} else {
				c.cones[key] = answer.cone
			}
		}
	}
}

// compute_cones answers the files of `queue` until it is empty.
fn compute_cones(queue chan string, cone_fn fn (string) ![]string) []ConeAnswer {
	mut answers := []ConeAnswer{}
	for {
		file := <-queue or { break }
		cone := cone_fn(file) or {
			answers << ConeAnswer{
				file:    file
				failure: err
			}
			continue
		}
		answers << ConeAnswer{
			file: file
			cone: cone
		}
	}
	return answers
}

// filter_changed is filter_changed_files_with on the cones of this cache. It computes the
// cones in parallel, except those of changed test files, which are selected without a cone.
pub fn (mut c ConeCache) filter_changed(files []string, changed []string) []string {
	if changed.len == 0 {
		return files
	}
	mut lookup := new_changed_lookup(changed)
	mut undecided := []string{cap: files.len}
	for file in files {
		if !lookup.is_affected(file) {
			undecided << file
		}
	}
	c.prefetch(undecided)
	return lookup.filter(files, fn [mut c] (file string) ![]string {
		return c.cone_for(file)
	})
}

// ChangedLookup answers whether a path is affected by the changed files of one selection.
struct ChangedLookup {
mut:
	keys         map[string]bool
	removed_dirs map[string]bool
	// Resolving links reads the file system, and most cones share most of their files.
	known map[string]bool
}

// new_changed_lookup returns the lookup for the paths `changed`.
fn new_changed_lookup(changed []string) ChangedLookup {
	mut lookup := ChangedLookup{}
	for path in changed {
		lookup.keys[resolved_path_key(path)] = true
		// Deleted sources no longer appear in the current dependency list.
		// Keep tests in, or importing, the affected module directory.
		if !os.exists(path) {
			lookup.removed_dirs[resolved_path_key(os.dir(path.trim_right('/' + os.path_separator)))] = true
		}
	}
	return lookup
}

fn (mut lookup ChangedLookup) is_affected(path string) bool {
	if answer := lookup.known[path] {
		return answer
	}
	// A source that is itself a link belongs to the directory of the link.
	answer := lookup.keys[resolved_path_key(path)]
		|| (lookup.removed_dirs.len > 0 && lookup.removed_dirs[resolved_path_key(os.dir(path))])
	lookup.known[path] = answer
	return answer
}

// filter_changed_files_with keeps the test files whose dependency cone, or the test
// file itself, intersects `changed`. A cone that cannot be computed keeps the
// test: selection must fail open, never silently skip coverage.
pub fn filter_changed_files_with(files []string, changed []string, cone fn (string) ![]string) []string {
	if changed.len == 0 {
		return files
	}
	mut lookup := new_changed_lookup(changed)
	return lookup.filter(files, cone)
}

// filter does the work of filter_changed_files_with for the changed files of this lookup.
fn (mut lookup ChangedLookup) filter(files []string, cone fn (string) ![]string) []string {
	mut selected := []string{}
	for file in files {
		if lookup.is_affected(file) {
			selected << file
			continue
		}
		deps := cone(file) or {
			selected << file
			continue
		}
		for dep in deps {
			if lookup.is_affected(dep) {
				selected << file
				break
			}
		}
	}
	return selected
}
