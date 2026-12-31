module find

import os

// Options configures a directory traversal. It can be shared between
// find-like and grep-like consumers so they apply identical ignore rules,
// depth limits, and symlink policy.
@[params]
pub struct Options {
pub:
	max_depth       int // 0 means unlimited; direct children of root are at depth 1.
	include_dirs    bool
	follow_symlinks bool // false by default; symlinks inside root are never descended into.
	extensions      []string
	rules           ?&IgnoreRules // optional shared rules, set as `rules: &my_rules`
}

// Entry describes one visited path. `path` is relative to the search root and
// always uses `/` separators; the root itself is never emitted.
pub struct Entry {
pub:
	path   string
	is_dir bool
	size   i64
}

// walk traverses `root` in deterministic lexical order (depth-first, pre-order)
// and calls `visit` for each selected entry. Symlinks inside `root` are not
// descended into unless `opts.follow_symlinks` is true; even then, descent is
// confined to `root` and guarded against symlink cycles. Paths ignored by
// `opts.rules` are skipped before any visit or recursion, so ignored
// directories are never read. Errors from `visit` are returned immediately.
// Backslashes in POSIX file names are preserved.
pub fn walk(root string, opts Options, visit fn (Entry) !) ! {
	if root == '' {
		return error('find: root must not be empty')
	}
	root_real := os.real_path(root)
	if !os.is_dir(root_real) {
		return error('find: root is not a directory: ${root}')
	}
	mut visited := map[string]bool{}
	visited[root_real] = true
	return walk_children(root, root_real, '', 1, opts, mut visited, visit)
}

fn walk_children(base string, root_real string, rel_dir string, depth int, opts Options,
	mut visited map[string]bool, visit fn (Entry) !) ! {
	if opts.max_depth > 0 && depth > opts.max_depth {
		return
	}
	dir_path := if rel_dir == '' { base } else { join_rel(base, rel_dir) }
	mut names := os.ls(dir_path) or {
		return error('find: cannot list ${dir_path}: ${err}')
	}
	names.sort()
	for name in names {
		if name == '.' || name == '..' || name.contains('/') {
			continue
		}
		$if windows {
			if name.contains('\\') { continue }
		}
		rel := if rel_dir == '' { name } else { '${rel_dir}/${name}' }
		full := join_rel(base, rel)
		mut st := os.lstat(full) or {
			// A file that vanished between listing and stat is skipped.
			continue
		}
		// On Windows, lstat follows directory symlinks and junctions, so the
		// reparse-point check in os.is_link is required to detect them.
		is_link := $if windows {
			os.is_link(full)
		} $else {
			st.get_filetype() == .symbolic_link
		}
		if is_link && opts.follow_symlinks {
			st = os.stat(full) or { continue }
		}
		is_dir := if is_link {
			opts.follow_symlinks && st.get_filetype() == .directory
		} else {
			st.get_filetype() == .directory
		}
		if rules := opts.rules {
			if rules.ignored_relative(rel, is_dir) {
				continue
			}
		}
		if is_dir && !can_descend(root_real, full, mut visited) {
			continue
		}
		if !is_dir && !matches_extensions(rel, opts.extensions) {
			continue
		}
		if !is_dir || opts.include_dirs {
			visit(Entry{
				path:   rel
				is_dir: is_dir
				size:   if is_dir {
					0
				} else if is_link && !opts.follow_symlinks {
					0
				} else {
					i64(st.size)
				}
			}) or { return err }
		}
		if is_dir {
			walk_children(base, root_real, rel, depth + 1, opts, mut visited, visit)!
		}
	}
}

fn can_descend(root_real string, path string, mut visited map[string]bool) bool {
	real := os.real_path(path)
	if !is_within(root_real, real) {
		return false
	}
	if visited[real] {
		return false
	}
	visited[real] = true
	return true
}

fn is_within(root_real string, candidate string) bool {
	if candidate == root_real {
		return true
	}
	prefix := root_real.trim_right(os.path_separator)
	return candidate.starts_with(prefix + os.path_separator)
}

fn matches_extensions(rel string, exts []string) bool {
	if exts.len == 0 {
		return true
	}
	for ext in exts {
		if ext == '' {
			return true
		}
		needle := if ext.starts_with('.') { ext } else { '.${ext}' }
		if rel.ends_with(needle) {
			return true
		}
	}
	return false
}

fn join_rel(base string, rel string) string {
	$if windows {
		return os.join_path(base, rel.replace('/', os.path_separator))
	} $else {
		return base.trim_right('/') + '/' + rel
	}
}
