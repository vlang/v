module fs

import io
import os
import path

// OsFS is a disk-backed filesystem rooted at an existing directory. Paths are
// slash-separated and validated by `valid_path`, with `.` naming the root.
// The root is stored as a cleaned absolute path with '/' separators, and is
// converted to native separators only when calling `os` functions.
pub struct OsFS {
	root string
}

// new_os_fs returns an `OsFS` rooted at the existing directory `root`.
// Relative roots are resolved against the current working directory.
pub fn new_os_fs(root string) !&OsFS {
	abs := os.abs_path(root)
	if !os.is_dir(abs) {
		return error('fs: root `${root}` is not an existing directory')
	}
	mut normalized := abs
	$if windows {
		normalized = normalized.replace('\\', '/')
	}
	had_trailing := normalized.ends_with('/')
	normalized = path.clean(normalized)
	if had_trailing && !normalized.ends_with('/') {
		normalized += '/'
	}
	return &OsFS{
		root: normalized
	}
}

// normalize_name validates `name` and returns its slash-separated form.
// On Windows, backslashes are treated as separators so they cannot escape root.
fn normalize_name(name string) !string {
	mut rel := name
	$if windows {
		rel = rel.replace('\\', '/')
	}
	if !valid_path(rel) {
		return error('fs: invalid path `${name}`')
	}
	return rel
}

// slash_path joins the validated relative name `rel` with the root using '/'.
fn (filesystem &OsFS) slash_path(rel string) string {
	if rel == '.' {
		return filesystem.root
	}
	base := filesystem.root.trim_right('/')
	if base == '' {
		return '/' + rel
	}
	return base + '/' + rel
}

// native_path converts the validated relative name `rel` to a native OS path.
fn (filesystem &OsFS) native_path(rel string) string {
	return filesystem.slash_path(rel).replace('/', os.path_separator)
}

// ensure_parent_dirs creates missing parent directories of `rel`.
fn (filesystem &OsFS) ensure_parent_dirs(rel string) ! {
	parent := path.dir(rel)
	if parent == '.' {
		return
	}
	os.mkdir_all(filesystem.native_path(parent))!
}

// open_os_file opens `name` as an `OsFile` for reading or directory listing.
fn (filesystem &OsFS) open_os_file(name string) !OsFile {
	rel := normalize_name(name)!
	full := filesystem.native_path(rel)
	if os.is_dir(full) {
		// Windows cannot open directories as `os.File`. `os_file_from_path`
		// validates its argument with `valid_path`, which rejects absolute roots
		// on Unix, so a path-only `OsFile` is built directly here.
		slash_full := filesystem.slash_path(rel)
		if valid_path(slash_full) {
			return os_file_from_path(slash_full)!
		}
		return OsFile{ path_: full }
	}
	f := os.open_file(full, 'r')!
	return os_file_at(f, full)
}

// open opens `name` for reading, returning an `OsFile` that also supports
// `stat` and `read_dir`.
pub fn (filesystem &OsFS) open(name string) !File {
	return File(filesystem.open_os_file(name)!)
}

// read_file returns the full contents of the named file.
pub fn (filesystem &OsFS) read_file(name string) ![]u8 {
	rel := normalize_name(name)!
	if os.is_dir(filesystem.native_path(rel)) {
		return error('fs: `${name}` is a directory')
	}
	mut file := filesystem.open_os_file(name)!
	defer {
		file.close()
	}
	return io.read_all(reader: file, read_to_end_of_stream: true)!
}

// read_dir returns the sorted direct children of the named directory.
pub fn (filesystem &OsFS) read_dir(name string) ![]DirEntry {
	rel := normalize_name(name)!
	full := filesystem.native_path(rel)
	mut names := os.ls(full)!
	names.sort()
	prefix := if rel == '.' { '' } else { rel + '/' }
	mut entries := []DirEntry{cap: names.len}
	for child in names {
		child_rel := if prefix == '' { child } else { prefix + child }
		child_full := full + '/' + child
		st := os.lstat(child_full)!
		entries << file_info_to_dir_entry(OsFileInfo{
			path_: child_rel
			stat_: st
		})
	}
	return entries
}

// stat returns `FileInfo` for the named file or directory.
pub fn (filesystem &OsFS) stat(name string) !FileInfo {
	rel := normalize_name(name)!
	st := os.stat(filesystem.native_path(rel))!
	return OsFileInfo{
		path_: rel
		stat_: st
	}
}

// glob_in matches the leading element of `elems` in `dir_rel` and recurses
// into matching directories for the remaining elements.
fn (filesystem &OsFS) glob_in(dir_rel string, elems []string) ![]string {
	dir_name := if dir_rel == '' { '.' } else { dir_rel }
	entries := filesystem.read_dir(dir_name) or { return []string{} }
	elem := elems[0]
	rest := elems[1..]
	mut matches := []string{}
	for entry in entries {
		if !path.match(elem, entry.name())! {
			continue
		}
		child_rel := if dir_rel == '' {
			entry.name()
		} else {
			dir_rel + '/' + entry.name()
		}
		if rest.len == 0 {
			matches << child_rel
		} else if entry.is_dir() {
			matches << filesystem.glob_in(child_rel, rest)!
		}
	}
	return matches
}

// glob returns the sorted paths matching `pattern`. Wildcards match within one
// slash-separated element; missing or unreadable directories contribute nothing.
pub fn (filesystem &OsFS) glob(pattern string) ![]string {
	rel := normalize_name(pattern)!
	if !has_glob_meta(rel) {
		os.stat(filesystem.native_path(rel)) or { return []string{} }
		return [rel]
	}
	elems := rel.split('/')
	for elem in elems {
		path.match(elem, '')!
	}
	mut matches := filesystem.glob_in('', elems)!
	matches.sort()
	return matches
}

// sub returns an `OsFS` rooted at the existing directory `dir`.
pub fn (filesystem &OsFS) sub(dir string) !FS {
	rel := normalize_name(dir)!
	if rel == '.' {
		return filesystem
	}
	if !os.is_dir(filesystem.native_path(rel)) {
		return error('fs: missing directory `${dir}`')
	}
	return FS(&OsFS{
		root: filesystem.slash_path(rel)
	})
}

// write_file replaces the contents of `name` with `data`, creating missing
// parent directories as needed.
pub fn (filesystem &OsFS) write_file(name string, data []u8) ! {
	rel := normalize_name(name)!
	full := filesystem.native_path(rel)
	if os.is_dir(full) {
		return error('fs: `${name}` is a directory')
	}
	filesystem.ensure_parent_dirs(rel)!
	os.write_file(full, data.bytestr())!
}

// create creates or truncates `name` and returns a readable `OsFile` handle.
// Missing parent directories are created as needed.
pub fn (filesystem &OsFS) create(name string) !File {
	rel := normalize_name(name)!
	full := filesystem.native_path(rel)
	if os.is_dir(full) {
		return error('fs: `${name}` is a directory')
	}
	filesystem.ensure_parent_dirs(rel)!
	f := os.open_file(full, 'w+', 0o666)!
	return File(os_file_at(f, full))
}
