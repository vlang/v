module fs

import io
import os
import path

// FileInfo describes a file or directory entry.
pub interface FileInfo {
	name() string
	size() u64
	mode() os.FileMode
	mod_time() i64
	is_dir() bool
}

// DirEntry describes a single directory entry.
pub interface DirEntry {
	name() string
	is_dir() bool
	typ() os.FileType
	info() !FileInfo
}

// File is the minimum interface required to read from a filesystem entry.
pub interface File {
	io.Reader
	stat() !FileInfo
mut:
	close()
}

// SeekFile is a File that can move its read position.
pub interface SeekFile {
	File
mut:
	seek(pos i64, mode os.SeekMode) !
}

// ReadAtFile is a File that can read at an offset without moving its read
// position, which lets several readers share one file.
pub interface ReadAtFile {
	File
mut:
	read_at(mut buf []u8, offset i64) !int
}

// FS opens slash-separated paths that pass `valid_path`.
pub interface FS {
	open(name string) !File
}

// ReadDirFile can read directory entries directly from an opened file.
pub interface ReadDirFile {
	File
mut:
	read_dir(n int) ![]DirEntry
}

// ReadDirFS can read a directory without first opening it as a `File`.
pub interface ReadDirFS {
	read_dir(name string) ![]DirEntry
}

// ReadFileFS can read a whole file without first opening it as a `File`.
pub interface ReadFileFS {
	read_file(name string) ![]u8
}

// StatFS can stat a path without first opening it as a `File`.
pub interface StatFS {
	stat(name string) !FileInfo
}

// GlobFS can expand glob patterns within a filesystem.
pub interface GlobFS {
	glob(pattern string) ![]string
}

// SubFS can return a filesystem rooted at a subdirectory.
pub interface SubFS {
	sub(dir string) !FS
}

struct FileInfoDirEntry {
	source FileInfo
}

fn (entry FileInfoDirEntry) name() string {
	return entry.source.name()
}

fn (entry FileInfoDirEntry) is_dir() bool {
	return entry.source.is_dir()
}

fn (entry FileInfoDirEntry) typ() os.FileType {
	return entry.source.mode().typ
}

fn (entry FileInfoDirEntry) info() !FileInfo {
	return entry.source
}

fn sort_dir_entries(mut entries []DirEntry) {
	entries.sort(a.name() < b.name())
}

// valid_path reports whether `name` is a valid slash-separated path for `FS.open`.
pub fn valid_path(name string) bool {
	if name == '.' {
		return true
	}
	if name.len == 0 {
		return false
	}
	for elem in name.split('/') {
		if elem.len == 0 || elem == '.' || elem == '..' {
			return false
		}
	}
	return true
}

// file_info_to_dir_entry wraps a `FileInfo` in a `DirEntry`.
pub fn file_info_to_dir_entry(info FileInfo) DirEntry {
	return FileInfoDirEntry{
		source: info
	}
}

// read_file reads the named file from `filesystem`.
pub fn read_file(filesystem FS, name string) ![]u8 {
	if filesystem is ReadFileFS {
		reader := filesystem as ReadFileFS
		return reader.read_file(name)
	}
	mut file := filesystem.open(name)!
	defer {
		file.close()
	}
	reader := file as io.Reader
	return io.read_all(
		reader:                reader
		read_to_end_of_stream: true
	)
}

// read_file_range reads at most `len` bytes of the named file, starting at
// `offset`. It uses `ReadAtFile` or `SeekFile` when the file supports them, and
// reads the whole file otherwise. A short result means the file ended.
pub fn read_file_range(filesystem FS, name string, offset i64, len int) ![]u8 {
	if offset < 0 || len < 0 {
		return error('fs: invalid read range')
	}
	mut file := filesystem.open(name)!
	defer {
		file.close()
	}
	mut buf := []u8{len: len}
	if mut file is ReadAtFile {
		mut total := 0
		for total < len {
			// A view of the caller's buffer, not a copy: read_at fills it.
			mut rest := unsafe { buf[total..] }
			n := file.read_at(mut rest, offset + i64(total)) or {
				if err is io.Eof || err is os.Eof {
					break
				}
				return err
			}
			if n == 0 {
				break
			}
			total += n
		}
		return buf[..total]
	}
	if mut file is SeekFile {
		file.seek(offset, .start)!
		mut total := 0
		for total < len {
			// A view of the caller's buffer, not a copy: read_at fills it.
			mut rest := unsafe { buf[total..] }
			n := file.read(mut rest) or {
				if err is io.Eof || err is os.Eof {
					break
				}
				return err
			}
			if n == 0 {
				break
			}
			total += n
		}
		return buf[..total]
	}
	reader := file as io.Reader
	all := io.read_all(
		reader:                reader
		read_to_end_of_stream: true
	)!
	if offset >= all.len {
		return []u8{}
	}
	start := int(offset)
	end := if start + len > all.len { all.len } else { start + len }
	return all[start..end].clone()
}

// read_dir reads and sorts the named directory from `filesystem`.
pub fn read_dir(filesystem FS, name string) ![]DirEntry {
	if filesystem is ReadDirFS {
		reader := filesystem as ReadDirFS
		mut entries := reader.read_dir(name)!
		sort_dir_entries(mut entries)
		return entries
	}
	mut file := filesystem.open(name)!
	defer {
		file.close()
	}
	if mut file is ReadDirFile {
		mut entries := file.read_dir(-1)!
		sort_dir_entries(mut entries)
		return entries
	}
	return error('fs: `${name}` does not support read_dir')
}

// stat returns file information for the named path from `filesystem`.
pub fn stat(filesystem FS, name string) !FileInfo {
	if filesystem is StatFS {
		stats := filesystem as StatFS
		return stats.stat(name)
	}
	mut file := filesystem.open(name)!
	defer {
		file.close()
	}
	return file.stat()
}

fn has_meta(pattern string) bool {
	for c in pattern {
		if c in [`*`, `?`, `[`, `\\`] {
			return true
		}
	}
	return false
}

// glob returns the sorted names in `filesystem` matching `pattern`.
// `*`, `?` and `[...]` match within one slash-separated element, like `path.match`.
// A malformed pattern is an error; a missing or unreadable directory contributes nothing.
pub fn glob(filesystem FS, pattern string) ![]string {
	if !valid_path(pattern) {
		return error('fs: invalid glob pattern `${pattern}`')
	}
	if filesystem is GlobFS {
		globber := filesystem as GlobFS
		return globber.glob(pattern)
	}
	if !has_meta(pattern) {
		stat(filesystem, pattern) or { return []string{} }
		return [pattern]
	}
	split_dir, file := path.split(pattern)
	dir := if split_dir == '' { '.' } else { split_dir[..split_dir.len - 1] }
	mut matches := []string{}
	if has_meta(dir) {
		for sub_dir in glob(filesystem, dir)! {
			matches << glob(filesystem, path.join(sub_dir, file))!
		}
	} else {
		for entry in read_dir(filesystem, dir) or { return []string{} } {
			if path.match(file, entry.name())! {
				matches << path.join(dir, entry.name())
			}
		}
	}
	matches.sort()
	return matches
}

struct SubFSImpl {
	fs  FS
	dir string
}

// sub returns a filesystem rooted at `dir`. A backend that implements `SubFS`
// is asked first; otherwise a wrapper prefixes every name with `dir`.
pub fn sub(filesystem FS, dir string) !FS {
	if !valid_path(dir) {
		return error('fs: invalid sub path `${dir}`')
	}
	if dir == '.' {
		return filesystem
	}
	if filesystem is SubFS {
		subber := filesystem as SubFS
		return subber.sub(dir)
	}
	return FS(SubFSImpl{
		fs:  filesystem
		dir: dir
	})
}

fn (s SubFSImpl) sub_path(name string) !string {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	return if name == '.' { s.dir } else { s.dir + '/' + name }
}

fn (s SubFSImpl) open(name string) !File {
	return s.fs.open(s.sub_path(name)!)
}

fn (s SubFSImpl) read_file(name string) ![]u8 {
	return read_file(s.fs, s.sub_path(name)!)
}

fn (s SubFSImpl) read_dir(name string) ![]DirEntry {
	return read_dir(s.fs, s.sub_path(name)!)
}

fn (s SubFSImpl) stat(name string) !FileInfo {
	return stat(s.fs, s.sub_path(name)!)
}

fn (s SubFSImpl) glob(pattern string) ![]string {
	mut matches := glob(s.fs, s.sub_path(pattern)!)!
	prefix := s.dir + '/'
	for i, name in matches {
		if name == s.dir {
			matches[i] = '.'
		} else if name.starts_with(prefix) {
			matches[i] = name[prefix.len..]
		}
	}
	return matches
}

fn (s SubFSImpl) sub(dir string) !FS {
	if !valid_path(dir) {
		return error('fs: invalid sub path `${dir}`')
	}
	return FS(SubFSImpl{
		fs:  s.fs
		dir: if dir == '.' { s.dir } else { s.dir + '/' + dir }
	})
}

// WalkPending is a path that walk_dir still has to visit.
struct WalkPending {
	path string
	// known says `typ` came from the listing of its directory, so the entry is
	// not looked up again, and a symbolic link is never descended into.
	typ   os.FileType
	known bool
}

// walk_dir traverses `filesystem` from `root` and calls `cb` for every entry,
// directories included, in lexical order. It is the counterpart of Go's
// `fs.WalkDir`, and uses the same action and entry types as `os.walk_dir`.
//
// Returning `.skip_dir` leaves the directory that was just reported unread, and
// has no effect on a non-directory. Returning `.stop` ends the walk with no
// error. An entry that cannot be stat'ed, or a directory that cannot be listed,
// is reported through `entry.err` instead of aborting the walk; `walk_dir`
// itself only fails when `root` is not a valid path.
//
// An entry that a directory listing reports as a symbolic link is reported but
// never followed, so a link cycle cannot make the walk run forever.
pub fn walk_dir(filesystem FS, root string, cb os.WalkDirFn) ! {
	if !valid_path(root) {
		return error('fs: walk_dir needs a valid root path')
	}
	mut pending := [WalkPending{ path: root }]
	for pending.len > 0 {
		cur := pending.pop()
		mut typ := cur.typ
		if !cur.known {
			info := stat(filesystem, cur.path) or {
				if cb(cur.path, os.WalkDirEntry{
					name: path.base(cur.path)
					err:  err
				}) == .stop {
					return
				}
				continue
			}
			typ = info.mode().typ
		}
		entry := os.WalkDirEntry{
			name:   path.base(cur.path)
			typ:    typ
			is_dir: typ == .directory
		}
		mut descend := true
		match cb(cur.path, entry) {
			.stop {
				return
			}
			.skip_dir {
				descend = false
			}
			.proceed {}
		}
		if !descend || !entry.is_dir {
			continue
		}
		entries := read_dir(filesystem, cur.path) or {
			if cb(cur.path, os.WalkDirEntry{ ...entry, err: err }) == .stop {
				return
			}
			continue
		}
		// read_dir sorts, and the stack pops, so push in reverse to visit in order.
		for i := entries.len - 1; i >= 0; i-- {
			child_typ := entries[i].typ()
			pending << WalkPending{
				path:  if cur.path == '.' {
					entries[i].name()
				} else {
					cur.path + '/' + entries[i].name()
				}
				typ:   child_typ
				known: child_typ != .unknown
			}
		}
	}
}
