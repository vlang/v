module testing

import os
import rand
import v.cmdexec

// path_key normalizes a path for set membership: absolute, normalized
// separators, and case-insensitive on Windows.
pub fn path_key(path string) string {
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

// filter_changed_files keeps the test files whose dependency cone, or the test
// file itself, intersects `changed`. A cone that cannot be computed keeps the
// test: selection must fail open, never silently skip coverage.
pub fn filter_changed_files(files []string, changed []string, vexe string, vargs []string) []string {
	return filter_changed_files_with(files, changed, fn [vexe, vargs] (file string) ![]string {
		return dependency_files(vexe, vargs, file)
	})
}

// filter_changed_files_with is filter_changed_files with an injectable cone
// function, so selection logic is testable without invoking the compiler.
pub fn filter_changed_files_with(files []string, changed []string, cone fn (string) ![]string) []string {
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
		deps := cone(file) or {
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
