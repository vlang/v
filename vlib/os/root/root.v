// Copyright (c) 2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Port of Go 1.24's os.Root: directory-limited filesystem access.
module root

import os

const escape_msg = 'os.root: path escapes root directory'

// Root limits filesystem operations to a single directory tree.
// It stores the canonical absolute path of the root directory.
pub struct Root {
	root string
}

// open_root opens `path` as a root directory and returns its canonical path.
// Symbolic links in `path` are followed. It fails when `path` cannot be
// resolved or does not name a directory.
pub fn open_root(path string) !Root {
	if path == '' {
		return error('os.root: empty root path')
	}
	canonical := os.real_path(path)
	if !os.is_abs_path(canonical) || !os.is_dir(canonical) {
		return error('os.root: cannot open root `${path}`')
	}
	return Root{
		root: canonical
	}
}

// root_path returns the canonical absolute path of the root directory.
pub fn (r &Root) root_path() string {
	return r.root
}

// split_components splits a path using the platform's path separators.
// On Windows both '/' and '\\' separate; elsewhere only '/' does.
fn split_components(path string) []string {
	$if windows {
		return path.split_any('/\\')
	} $else {
		return path.split('/')
	}
}

// is_rooted_path reports whether `path` is absolute, volume-relative, or
// rooted on the current drive, and therefore cannot name a path inside a root.
fn is_rooted_path(path string) bool {
	if path == '' {
		return false
	}
	if os.is_abs_path(path) {
		return true
	}
	$if windows {
		if path.len >= 2 && path[1] == `:` && ((path[0] >= `a` && path[0] <= `z`)
			|| (path[0] >= `A` && path[0] <= `Z`)) {
			return true
		}
		if path[0] == `/` || path[0] == `\\` {
			return true
		}
	}
	return false
}

// is_within_root reports whether `path` is `root` itself or lies below it.
// On Windows the comparison is case-insensitive, matching the filesystem.
fn is_within_root(root string, path string) bool {
	mut r := root
	mut p := path
	$if windows {
		r = root.to_lower()
		p = path.to_lower()
	}
	prefix := r.trim_right(os.path_separator)
	return p == prefix || p.starts_with(prefix + os.path_separator)
}

// check_symlink_target verifies that a relative symlink target does not leave
// the root at any point, including through `..` components, and does not reach
// outside through symlinks in its own path.
$if !windows {
	fn check_symlink_target(root string, link_path string, name string) ! {
		target := os.readlink(link_path) or { return error('${escape_msg}: ${name}') }
		if is_rooted_path(target) {
			return error('${escape_msg}: ${name}')
		}
		parent := os.dir(link_path)
		if !is_within_root(root, parent) {
			return error('${escape_msg}: ${name}')
		}
		prefix := root.trim_right(os.path_separator)
		mut depth := 0
		if parent.len > prefix.len {
			for part in split_components(parent[prefix.len + 1..]) {
				if part == '' || part == '.' {
					continue
				}
				if part == '..' {
					depth--
				} else {
					depth++
				}
			}
		}
		for part in split_components(target) {
			if part == '' || part == '.' {
				continue
			}
			if part == '..' {
				depth--
				if depth < 0 {
					return error('${escape_msg}: ${name}')
				}
			} else {
				depth++
			}
		}
		resolved := os.real_path(os.join_path_single(parent, target))
		if !is_within_root(root, resolved) {
			return error('${escape_msg}: ${name}')
		}
	}
}

// resolve validates `name` relative to the root and returns the canonical path
// for the operation. It rejects absolute paths and any `..` that climbs above
// the root. Existing prefixes are resolved through os.real_path and checked to
// stay within the root, so symlinks in intermediate directories cannot escape.
// When `follow_final` is false, the last component is not followed, matching
// operations such as lstat, readlink, remove and symlink.
fn (r &Root) resolve(name string, follow_final bool) !string {
	if name == '' {
		return error('os.root: empty path')
	}
	if is_rooted_path(name) {
		return error('${escape_msg}: ${name}')
	}
	mut parts := []string{}
	mut depth := 0
	for part in split_components(name) {
		if part == '' || part == '.' {
			continue
		}
		if part == '..' {
			depth--
			if depth < 0 {
				return error('${escape_msg}: ${name}')
			}
			parts.pop()
			continue
		}
		parts << part
		depth++
	}
	mut candidate := r.root
	mut missing := []string{}
	for idx, part in parts {
		next := os.join_path_single(candidate, part)
		if idx == parts.len - 1 && !follow_final {
			candidate = next
			continue
		}
		if _ := os.lstat(next) {
			resolved := os.real_path(next)
			if !is_within_root(r.root, resolved) {
				return error('${escape_msg}: ${name}')
			}
			$if !windows {
				if os.is_link(next) {
					check_symlink_target(r.root, next, name)!
				}
			}
			candidate = resolved
		} else {
			// The remaining components do not exist yet; keep them lexically.
			for j := idx; j < parts.len; j++ {
				missing << parts[j]
			}
			break
		}
	}
	for part in missing {
		candidate = os.join_path_single(candidate, part)
	}
	return candidate
}

// open opens the named file in the root for reading.
pub fn (r &Root) open(name string) !os.File {
	return os.open(r.resolve(name, true)!)
}

// create creates or truncates the named file in the root for writing.
pub fn (r &Root) create(name string) !os.File {
	return os.create(r.resolve(name, true)!)
}

// open_file opens or creates the named file in the root with `mode` and
// optional permissions, following os.open_file.
pub fn (r &Root) open_file(name string, mode string, options ...int) !os.File {
	return os.open_file(r.resolve(name, true)!, mode, ...options)
}

// read_file reads the contents of the named file in the root.
pub fn (r &Root) read_file(name string) !string {
	return os.read_file(r.resolve(name, true)!)
}

// write_file writes `text` to the named file in the root, creating or
// truncating it.
pub fn (r &Root) write_file(name string, text string) ! {
	return os.write_file(r.resolve(name, true)!, text)
}

// mkdir creates the named directory in the root.
pub fn (r &Root) mkdir(name string, params os.MkdirParams) ! {
	return os.mkdir(r.resolve(name, true)!, params)
}

// mkdir_all creates the named directory and any missing parents in the root.
pub fn (r &Root) mkdir_all(name string, params os.MkdirParams) ! {
	return os.mkdir_all(r.resolve(name, true)!, params)
}

// stat returns metadata for the named file in the root, following symlinks.
pub fn (r &Root) stat(name string) !os.Stat {
	return os.stat(r.resolve(name, true)!)
}

// lstat returns metadata for the named file in the root, without following a
// final symbolic link.
pub fn (r &Root) lstat(name string) !os.Stat {
	return os.lstat(r.resolve(name, false)!)
}

// remove removes the named file, symbolic link or empty directory in the root.
pub fn (r &Root) remove(name string) ! {
	path := r.resolve(name, false)!
	$if windows {
		// _wremove refuses empty directories; os.rmdir removes them and
		// directory reparse points themselves on Windows.
		if os.is_dir(path) {
			return os.rmdir(path)
		}
	}
	return os.rm(path)
}

// remove_all removes the named file or directory tree in the root.
pub fn (r &Root) remove_all(name string) ! {
	return os.rmdir_all(r.resolve(name, false)!)
}

// rename moves oldname to newname within the root.
pub fn (r &Root) rename(oldname string, newname string) ! {
	return os.rename(r.resolve(oldname, false)!, r.resolve(newname, false)!)
}

// link creates newname as a hard link to oldname within the root.
pub fn (r &Root) link(oldname string, newname string) ! {
	return os.link(r.resolve(oldname, false)!, r.resolve(newname, false)!)
}

// symlink creates newname as a symbolic link pointing to oldname.
// `oldname` is not validated and may point outside the root, but operations
// that follow the link through the root will reject it.
pub fn (r &Root) symlink(oldname string, newname string) ! {
	return os.symlink(oldname, r.resolve(newname, false)!)
}

// readlink returns the target text of the named symbolic link in the root.
pub fn (r &Root) readlink(name string) !string {
	return os.readlink(r.resolve(name, false)!)
}

// chmod changes the permission bits of the named file in the root.
pub fn (r &Root) chmod(name string, mode int) ! {
	return os.chmod(r.resolve(name, true)!, mode)
}

// chown changes the owner and group of the named file in the root.
pub fn (r &Root) chown(name string, owner int, group int) ! {
	return os.chown(r.resolve(name, true)!, owner, group)
}

// lchown changes the owner and group of the named file in the root without
// following a final symbolic link. It is not supported on Windows.
pub fn (r &Root) lchown(name string, owner int, group int) ! {
	return root_lchown(r.resolve(name, false)!, owner, group)
}

// chtimes changes the access and modification times of the named file in the
// root, given as seconds since the Unix epoch (as in os.utime).
pub fn (r &Root) chtimes(name string, atime i64, modtime i64) ! {
	return os.utime(r.resolve(name, true)!, atime, modtime)
}
