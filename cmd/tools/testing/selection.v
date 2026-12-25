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
	root := root_result.output.trim_space()
	if root.len == 0 {
		return error('git rev-parse returned no repository root')
	}
	ref := if base == '' { 'HEAD' } else { base }
	mut commands := [][]string{}
	commands << ['git', 'diff', '--name-only', '${ref}...HEAD']
	commands << ['git', 'diff', '--name-only', 'HEAD']
	commands << ['git', 'ls-files', '--others', '--exclude-standard']
	mut changed := []string{}
	for command in commands {
		result := os.exec_opt(command)!
		if result.exit_code != 0 {
			return error(result.output.trim_space())
		}
		for line in result.output.split_into_lines() {
			relative := line.trim_space()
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
	for path in changed {
		changed_keys[path_key(path)] = true
	}
	mut selected := []string{}
	for file in files {
		if changed_keys[path_key(file)] {
			selected << file
			continue
		}
		deps := cone(file) or {
			selected << file
			continue
		}
		mut affected := false
		for dep in deps {
			if changed_keys[path_key(dep)] {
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
