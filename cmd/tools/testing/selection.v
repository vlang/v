module testing

import os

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

// batch_dependency_files asks the compiler for every test file's cone in one
// `-print-v-files-manifest` invocation. The returned cones are conservative
// supersets (all files in locally imported module directories and builtin),
// so they are safe for affected-test selection. An error means the caller
// should fall back to exact `-print-v-files` cones.
pub fn batch_dependency_files(vexe string, vargs []string, files []string) !map[string][]string {
	if files.len == 0 {
		return map[string][]string{}
	}
	manifest := os.join_path(os.vtmp_dir(), 'vtest_cones_${os.getpid()}.txt')
	os.write_file(manifest, files.join('\n') + '\n')!
	defer {
		os.rm(manifest) or {}
	}
	mut command := [vexe, '-print-v-files-manifest', manifest]
	command << vargs
	result := os.exec_opt(command)!
	if result.exit_code != 0 {
		return error(result.output.trim_space())
	}
	mut cones := map[string][]string{}
	for line in result.output.split_into_lines() {
		parts := line.split('\t')
		if parts.len == 2 {
			cones[path_key(parts[0])] << parts[1]
		}
	}
	for file in files {
		if path_key(file) !in cones {
			return error('missing cone for `${file}`')
		}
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
