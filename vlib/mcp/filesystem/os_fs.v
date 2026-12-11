module filesystem

import io.fs
import os

// OsFS is an OS-backed implementation of `io.fs.FS`, `io.fs.ReadDirFS`,
// `io.fs.ReadFileFS` and `io.fs.StatFS`, confined to one root directory.
//
// Paths are slash- or backslash-separated and relative to the root. `..`
// segments are always rejected, and so are absolute paths outside the root.
// Symlinks that resolve outside the root are rejected too, unless
// `follow_symlinks` is set.
pub struct OsFS {
pub:
	// root is the directory every path resolves inside.
	root string
	// follow_symlinks allows a relative path to resolve outside root through
	// a symlink. Absolute paths are still confined to root.
	follow_symlinks bool
}

// new_os_fs returns an OS filesystem confined to `root`.
pub fn new_os_fs(root string, follow_symlinks bool) !OsFS {
	if root.trim_space() == '' {
		return error('os_fs: root is required')
	}
	if !os.exists(root) {
		return error('os_fs: root `${root}` does not exist')
	}
	if !os.is_dir(root) {
		return error('os_fs: root `${root}` is not a directory')
	}
	return OsFS{
		root:            os.real_path(root)
		follow_symlinks: follow_symlinks
	}
}

// valid_path reports whether `name` is a path this filesystem accepts: a
// relative path without `..` segments, or an absolute path inside the root.
pub fn (o &OsFS) valid_path(name string) bool {
	o.resolve(name) or { return false }
	return true
}

// resolve maps `name` to an absolute path under `root`.
//
// Relative paths are joined to the root and may not contain `..`. Absolute
// paths are accepted only when they resolve inside the root. Unless
// `follow_symlinks` is set, the existing part of the path is resolved through
// symlinks and must stay inside the root.
pub fn (o &OsFS) resolve(name string) !string {
	if name.contains('\0') {
		return error('os_fs: path contains a NUL byte')
	}
	if os.is_abs_path(name) {
		full := resolve_existing_ancestor(os.norm_path(name))!
		if !is_inside(o.root, full) {
			return error('os_fs: `${name}` is outside the filesystem root')
		}
		return full
	}
	rel := normalize_relative_path(name)!
	candidate := os.norm_path(if rel == '.' { o.root } else { os.join_path(o.root, rel) })
	if o.follow_symlinks {
		return candidate
	}
	resolved := resolve_existing_ancestor(candidate)!
	if !is_inside(o.root, resolved) {
		return error('os_fs: `${name}` escapes the filesystem root through a symlink')
	}
	return resolved
}

// normalize_relative_path turns a request path into a slash-separated relative
// path, rejecting absolute paths, drive-qualified paths and `..` segments.
fn normalize_relative_path(name string) !string {
	if name == '' || name == '.' {
		return '.'
	}
	normalized := name.replace('\\', '/')
	if normalized.starts_with('/') {
		return error('os_fs: absolute paths are not allowed: `${name}`')
	}
	bytes := normalized.bytes()
	if bytes.len >= 2 && bytes[1] == `:` && bytes[0].is_letter() {
		return error('os_fs: drive-qualified paths are not allowed: `${name}`')
	}
	mut parts := []string{}
	for part in normalized.split('/') {
		if part == '' || part == '.' {
			continue
		}
		if part == '..' {
			return error('os_fs: paths may not contain `..`: `${name}`')
		}
		parts << part
	}
	if parts.len == 0 {
		return '.'
	}
	return parts.join('/')
}

// resolve_existing_ancestor resolves the deepest existing ancestor of a
// possibly new path and re-attaches the missing components.
//
// `os.real_path` alone leaves `..` segments and symlinked parents untouched
// when the final entry does not exist, which is common for paths that a write
// tool is about to create.
fn resolve_existing_ancestor(path string) !string {
	mut ancestor := path
	mut missing := []string{}
	for !os.exists(ancestor) {
		if os.is_link(ancestor) {
			return error('os_fs: cannot resolve dangling symlink `${ancestor}`')
		}
		name := os.file_name(ancestor)
		// Backtracking through a missing directory cannot be resolved
		// physically: normalizing it could hide an existing symlink.
		if name == '.' || name == '..' {
			return error('os_fs: cannot resolve path `${path}` through a missing directory')
		}
		parent := os.dir(ancestor)
		if parent == ancestor {
			return error('os_fs: cannot resolve path `${path}`')
		}
		missing << name
		ancestor = parent
	}
	mut full := os.real_path(ancestor)
	for i := missing.len - 1; i >= 0; i-- {
		full = os.join_path(full, missing[i])
	}
	return os.norm_path(full)
}

// is_inside reports whether `path` is `base` itself or lies below it. The
// comparison is case-insensitive on Windows.
pub fn is_inside(base string, path string) bool {
	$if windows {
		b := base.replace('\\', '/').trim_right('/').to_lower()
		p := path.replace('\\', '/').trim_right('/').to_lower()
		return p == b || p.starts_with(b + '/')
	} $else {
		if path == base {
			return true
		}
		return path.starts_with(base.trim_right('/') + '/')
	}
}

// open opens a file under the root.
pub fn (o &OsFS) open(name string) !fs.File {
	full := o.resolve(name)!
	if os.is_dir(full) {
		return error('os_fs: `${name}` is a directory; use read_dir')
	}
	mut file := os.open(full)!
	return &OsFile{
		file: file
		path: full
	}
}

// read_dir lists a directory under the root, sorted by name.
pub fn (o &OsFS) read_dir(name string) ![]fs.DirEntry {
	full := o.resolve(name)!
	if !os.is_dir(full) {
		return error('os_fs: `${name}` is not a directory')
	}
	names := os.ls(full)!
	mut entries := []fs.DirEntry{cap: names.len}
	for entry_name in names {
		entries << OsDirEntry{
			entry_name: entry_name
			path:       os.join_path(full, entry_name)
		}
	}
	entries.sort(a.name() < b.name())
	return entries
}

// read_file reads a whole file under the root.
pub fn (o &OsFS) read_file(name string) ![]u8 {
	full := o.resolve(name)!
	if os.is_dir(full) {
		return error('os_fs: `${name}` is a directory')
	}
	return os.read_bytes(full)!
}

// stat returns information about a path under the root.
pub fn (o &OsFS) stat(name string) !fs.FileInfo {
	full := o.resolve(name)!
	return os_file_info(full)
}

// OsFile is an `io.fs.File` backed by an open `os.File`.
pub struct OsFile {
mut:
	file os.File
	path string
}

// read reads from the underlying file.
pub fn (mut f OsFile) read(mut buf []u8) !int {
	return f.file.read(mut buf)
}

// close closes the underlying file.
pub fn (mut f OsFile) close() {
	f.file.close()
}

// stat returns information about the open file.
pub fn (f &OsFile) stat() !fs.FileInfo {
	return os_file_info(f.path)
}

// OsFileInfo adapts `os.FileInfo` to `io.fs.FileInfo`.
pub struct OsFileInfo {
pub:
	// path is the full path the information was read from.
	path string
	// info is the OS metadata.
	info os.FileInfo
}

// name returns the base name of the file.
pub fn (fi OsFileInfo) name() string {
	return os.file_name(fi.path)
}

// size returns the file size in bytes.
pub fn (fi OsFileInfo) size() u64 {
	return fi.info.size
}

// mode returns the file mode.
pub fn (fi OsFileInfo) mode() os.FileMode {
	return fi.info.FileMode
}

// mod_time returns the modification time in Unix seconds.
pub fn (fi OsFileInfo) mod_time() i64 {
	return fi.info.mtime
}

// is_dir reports whether the path is a directory.
pub fn (fi OsFileInfo) is_dir() bool {
	return fi.info.typ == .directory
}

// OsDirEntry adapts an OS directory entry to `io.fs.DirEntry`.
pub struct OsDirEntry {
pub:
	// entry_name is the entry name without any directory part.
	entry_name string
	// path is the full path of the entry.
	path string
}

// name returns the entry name, without any directory part.
pub fn (e OsDirEntry) name() string {
	return e.entry_name
}

// is_dir reports whether the entry itself is a directory. Symlinks are not
// followed.
pub fn (e OsDirEntry) is_dir() bool {
	return e.typ() == .directory
}

// typ returns the entry file type, without following symlinks.
pub fn (e OsDirEntry) typ() os.FileType {
	return os.inode(e.path).typ
}

// info returns information about the entry.
pub fn (e OsDirEntry) info() !fs.FileInfo {
	return os_file_info(e.path)
}

// os_file_info returns `io.fs.FileInfo` for an existing path.
fn os_file_info(path string) !fs.FileInfo {
	if !os.exists(path) {
		return error('os_fs: `${path}` does not exist')
	}
	return OsFileInfo{
		path: path
		info: os.inode(path)
	}
}
