module fs

import io
import os
import path

struct MemFSState {
pub mut:
	files map[string][]u8
	dirs  map[string]bool
}

// MemFS is a writable in-memory filesystem. Paths are slash-separated and
// validated by `valid_path`; the root directory is `.`.
//
// Storage model: files are `map[string][]u8` and directories are a separate
// set of path strings (`dirs`). Parent directories of a file or created
// directory are added automatically, so empty directories can also exist.
// Both `create` and `write_file` create missing parent directories and fail
// if a parent component is already a regular file. `write_file` replaces the
// whole byte slice in one map assignment, so the replacement is atomic with
// respect to other operations and callers retain any slice they already read.
//
// Open handles use a backing-reference strategy: a `MemFile` refers to its
// `MemFS` and path, and fetches the current stored byte slice on each read or
// write. Writes commit immediately (extending with zero bytes when writing
// past the end), so `flush` is a no-op and other handles see updates right
// away. Directory handles snapshot their sorted direct children when opened.
// Modification times are fixed at 0 for deterministic metadata.
pub struct MemFS {
	state &MemFSState
}

// new_mem_fs creates an empty writable in-memory filesystem.
pub fn new_mem_fs() &MemFS {
	return &MemFS{
		state: &MemFSState{
			files: map[string][]u8{}
			dirs:  {
				'.': true
			}
		}
	}
}

// mutable_state returns a writable view of the interior state. The `fs.FS`
// interfaces require immutable receivers, so interior mutability needs one
// unsafe cast here; all subsequent reads and writes are ordinary V code.
fn (filesystem &MemFS) mutable_state() &MemFSState {
	return unsafe { &MemFSState(filesystem.state) }
}

// MemInfo implements `FileInfo` for a `MemFS` entry.
pub struct MemInfo {
pub:
	name_     string
	size_     u64
	typ       os.FileType
	mod_time_ i64
}

// name returns the base name of the entry.
pub fn (info MemInfo) name() string {
	return info.name_
}

// size returns the entry's size in bytes (0 for directories).
pub fn (info MemInfo) size() u64 {
	return info.size_
}

// mode returns read/write permissions for all users, plus execute on directories.
pub fn (info MemInfo) mode() os.FileMode {
	perm := os.FilePermission{
		read:    true
		write:   true
		execute: info.is_dir()
	}
	return os.FileMode{
		typ:    info.typ
		owner:  perm
		group:  perm
		others: perm
	}
}

// mod_time returns the entry's modification time (always 0 for MemFS).
pub fn (info MemInfo) mod_time() i64 {
	return info.mod_time_
}

// is_dir reports whether the entry is a directory.
pub fn (info MemInfo) is_dir() bool {
	return info.typ == .directory
}

// MemDirEntry implements `DirEntry` for a `MemFS` directory listing.
pub struct MemDirEntry {
pub:
	info MemInfo
}

// name returns the base name of the entry.
pub fn (entry MemDirEntry) name() string {
	return entry.info.name()
}

// is_dir reports whether the entry is a directory.
pub fn (entry MemDirEntry) is_dir() bool {
	return entry.info.is_dir()
}

// typ returns the entry's file type.
pub fn (entry MemDirEntry) typ() os.FileType {
	return entry.info.mode().typ
}

// info returns the entry's `FileInfo`.
pub fn (entry MemDirEntry) info() !FileInfo {
	return entry.info
}

// MemFile is an open handle to a `MemFS` file or directory.
// Regular-file handles implement `fs.File`, `fs.ReadDirFile` (erroring on
// non-directories), `io.ReaderWriter`, `io.Seeker`, `io.RandomReader`,
// `io.RandomWriter`, `io.Closer`, `io.Peeker`, `io.Sized`, `io.Flusher` and
// `io.ByteReader`, plus `stat()`.
pub struct MemFile {
	filesystem &MemFS
	name       string
mut:
	offset  i64
	closed  bool
	dir     bool
	entries []DirEntry
	dir_pos int
}

fn (filesystem &MemFS) is_dir(name string) bool {
	return name == '.' || name in filesystem.state.dirs
}

fn (filesystem &MemFS) entry_info(full string, base string) MemInfo {
	if full in filesystem.state.files {
		return MemInfo{
			name_:     base
			size_:     u64(filesystem.state.files[full].len)
			typ:       .regular
			mod_time_: 0
		}
	}
	return MemInfo{
		name_:     base
		size_:     0
		typ:       .directory
		mod_time_: 0
	}
}

fn (filesystem &MemFS) children(dir_name string) []DirEntry {
	prefix := if dir_name == '.' { '' } else { dir_name + '/' }
	mut names := []string{}
	for name in filesystem.state.files.keys() {
		if name.starts_with(prefix) {
			rest := name[prefix.len..]
			if rest.len > 0 && !rest.contains('/') {
				names << rest
			}
		}
	}
	for name in filesystem.state.dirs.keys() {
		if name == '.' || !name.starts_with(prefix) {
			continue
		}
		rest := name[prefix.len..]
		if rest.len > 0 && !rest.contains('/') {
			names << rest
		}
	}
	names.sort()
	mut entries := []DirEntry{cap: names.len}
	for child in names {
		full := if prefix == '' { child } else { prefix + child }
		entries << MemDirEntry{
			info: filesystem.entry_info(full, child)
		}
	}
	return entries
}

fn (filesystem &MemFS) ensure_parent_dirs(name string) ! {
	mut state := filesystem.mutable_state()
	parts := name.split('/')
	for i in 0 .. parts.len - 1 {
		cur := if i == 0 { parts[0] } else { parts[..i + 1].join('/') }
		if cur in state.files {
			return error('fs: `${cur}` is a file, not a directory')
		}
		state.dirs[cur] = true
	}
}

fn (filesystem &MemFS) ensure_dir(name string) ! {
	if name == '.' {
		return
	}
	if name in filesystem.state.files {
		return error('fs: `${name}` is a file, not a directory')
	}
	filesystem.ensure_parent_dirs(name)!
	mut state := filesystem.mutable_state()
	state.dirs[name] = true
}

// mkdir creates `name` as a directory along with any missing parent directories.
pub fn (filesystem &MemFS) mkdir(name string) ! {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	filesystem.ensure_dir(name)!
}

fn has_glob_meta(pattern string) bool {
	for c in pattern {
		if c in [`*`, `?`, `[`, `\\`] {
			return true
		}
	}
	return false
}

// open opens `name` for reading and writing (or as a directory handle).
pub fn (filesystem &MemFS) open(name string) !File {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	if filesystem.is_dir(name) {
		return File(MemFile{
			filesystem: filesystem
			name:       name
			dir:        true
			entries:    filesystem.children(name)
		})
	}
	if name in filesystem.state.files {
		return File(MemFile{
			filesystem: filesystem
			name:       name
		})
	}
	return error('fs: missing `${name}`')
}

// read_file returns a copy of the contents of the named file.
pub fn (filesystem &MemFS) read_file(name string) ![]u8 {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	if name in filesystem.state.files {
		return filesystem.state.files[name].clone()
	}
	return error('fs: missing `${name}`')
}

// read_dir returns the sorted direct children of the named directory.
pub fn (filesystem &MemFS) read_dir(name string) ![]DirEntry {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	if filesystem.is_dir(name) {
		return filesystem.children(name)
	}
	return error('fs: missing directory `${name}`')
}

// stat returns `FileInfo` for the named file or directory.
pub fn (filesystem &MemFS) stat(name string) !FileInfo {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	if filesystem.is_dir(name) || name in filesystem.state.files {
		return filesystem.entry_info(name, path.base(name))
	}
	return error('fs: missing `${name}`')
}

// glob returns the sorted paths in the filesystem matching `pattern`.
// Wildcards match within one slash-separated element, like `fs.glob`.
pub fn (filesystem &MemFS) glob(pattern string) ![]string {
	if !valid_path(pattern) {
		return error('fs: invalid glob pattern `${pattern}`')
	}
	if !has_glob_meta(pattern) {
		if filesystem.is_dir(pattern) || pattern in filesystem.state.files {
			return [pattern]
		}
		return []string{}
	}
	pat_elems := pattern.split('/')
	for elem in pat_elems {
		path.match(elem, '')!
	}
	mut candidates := filesystem.state.files.keys()
	candidates << filesystem.state.dirs.keys()
	mut matches := []string{}
	for name in candidates {
		if name == '.' {
			continue
		}
		elems := name.split('/')
		if elems.len != pat_elems.len {
			continue
		}
		mut ok := true
		for i, elem in pat_elems {
			if !path.match(elem, elems[i])! {
				ok = false
				break
			}
		}
		if ok {
			matches << name
		}
	}
	matches.sort()
	return matches
}

// sub returns a filesystem rooted at the directory `dir`.
pub fn (filesystem &MemFS) sub(dir string) !FS {
	if !valid_path(dir) {
		return error('fs: invalid sub path `${dir}`')
	}
	if !filesystem.is_dir(dir) {
		return error('fs: missing directory `${dir}`')
	}
	sub_fs := MemSubFS{
		base: filesystem
		dir:  dir
	}
	return FS(sub_fs)
}

// write_file atomically replaces the contents of `name` with a copy of `data`,
// creating missing parent directories as needed.
pub fn (filesystem &MemFS) write_file(name string, data []u8) ! {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	if filesystem.is_dir(name) {
		return error('fs: `${name}` is a directory')
	}
	filesystem.ensure_parent_dirs(name)!
	mut state := filesystem.mutable_state()
	state.files[name] = data.clone()
}

// create creates or truncates `name` and returns a writable handle.
// Missing parent directories are created as needed.
pub fn (filesystem &MemFS) create(name string) !File {
	filesystem.write_file(name, [])!
	return filesystem.open(name)!
}

fn (mut f MemFile) check_open() ! {
	if f.closed {
		return error('fs: `${f.name}` is closed')
	}
}

fn (mut f MemFile) check_file() ! {
	f.check_open()!
	if f.dir {
		return error('fs: `${f.name}` is a directory')
	}
}

fn (f MemFile) check_opened_file() ! {
	if f.closed {
		return error('fs: `${f.name}` is closed')
	}
	if f.dir {
		return error('fs: `${f.name}` is a directory')
	}
}

fn (f MemFile) write_at(pos i64, buf []u8) !int {
	f.check_opened_file()!
	if pos < 0 {
		return error('fs: negative write position for `${f.name}`')
	}
	if buf.len == 0 {
		return 0
	}
	if pos > i64(max_int - buf.len) {
		return error('fs: write position overflow for `${f.name}`')
	}
	mut state := f.filesystem.mutable_state()
	mut data := state.files[f.name]
	start := int(pos)
	end := start + buf.len
	if end > data.len {
		data << []u8{len: end - data.len}
	}
	// Borrow the target region without cloning the stored slice header.
	mut view := unsafe { data[start..end] }
	copy(mut view, buf)
	state.files[f.name] = data
	return buf.len
}

// read reads up to `buf.len` bytes from the current cursor, returning `io.Eof`
// when the cursor is at or past the end of the file.
pub fn (mut f MemFile) read(mut buf []u8) !int {
	f.check_file()!
	if buf.len == 0 {
		return 0
	}
	data := f.filesystem.state.files[f.name]
	if f.offset >= i64(data.len) {
		return io.Eof{}
	}
	start := int(f.offset)
	end := if i64(buf.len) > i64(data.len) - f.offset {
		data.len
	} else {
		start + buf.len
	}
	count := end - start
	mut view := unsafe { buf[..count] }
	src := unsafe { data[start..end] }
	n := copy(mut view, src)
	f.offset += n
	return n
}

// read_from reads up to `buf.len` bytes at `pos` without moving the cursor,
// returning 0 when `pos` is at or past the end of the file.
pub fn (f MemFile) read_from(pos u64, mut buf []u8) !int {
	f.check_opened_file()!
	data := f.filesystem.state.files[f.name]
	if buf.len == 0 || pos >= u64(data.len) {
		return 0
	}
	start := int(pos)
	end := if i64(buf.len) > i64(data.len) - i64(start) {
		data.len
	} else {
		start + buf.len
	}
	count := end - start
	mut view := unsafe { buf[..count] }
	src := unsafe { data[start..end] }
	return copy(mut view, src)
}

// write writes `buf` at the current cursor and advances it.
pub fn (mut f MemFile) write(buf []u8) !int {
	n := f.write_at(f.offset, buf)!
	f.offset += n
	return n
}

// write_to writes `buf` at `pos` without moving the cursor.
pub fn (f MemFile) write_to(pos u64, buf []u8) !int {
	if pos > i64(max_int) {
		return error('fs: write position overflow for `${f.name}`')
	}
	return f.write_at(i64(pos), buf)!
}

// seek repositions the cursor relative to `.start`, `.current` or `.end`.
pub fn (mut f MemFile) seek(pos i64, mode io.SeekMode) ! {
	f.check_file()!
	base := match mode {
		.start { i64(0) }
		.current { f.offset }
		.end { i64(f.filesystem.state.files[f.name].len) }
	}
	next := base + pos
	if next < 0 {
		return error('fs: negative seek position for `${f.name}`')
	}
	f.offset = next
}

// peek returns up to `n` bytes from the cursor without advancing it.
pub fn (mut f MemFile) peek(n int) ![]u8 {
	f.check_file()!
	if n < 0 {
		return error('fs: negative peek count for `${f.name}`')
	}
	if n == 0 {
		return []u8{}
	}
	data := f.filesystem.state.files[f.name]
	if f.offset >= i64(data.len) {
		return []u8{}
	}
	end := if i64(n) > i64(data.len) - f.offset {
		data.len
	} else {
		int(f.offset) + n
	}
	return data[int(f.offset)..end].clone()
}

// read_byte reads and returns the byte at the current cursor.
pub fn (mut f MemFile) read_byte() !u8 {
	mut b := [u8(0)]
	f.read(mut b)!
	return b[0]
}

// len returns the number of bytes remaining readable from the cursor.
pub fn (f MemFile) len() int {
	if f.closed || f.dir {
		return 0
	}
	data := f.filesystem.state.files[f.name]
	if f.offset >= i64(data.len) {
		return 0
	}
	return data.len - int(f.offset)
}

// flush is a no-op because writes commit immediately to the MemFS.
pub fn (mut f MemFile) flush() ! {
}

// close marks the handle closed; subsequent reads and writes return errors.
pub fn (mut f MemFile) close() {
	f.closed = true
}

// read_dir returns up to `n` remaining directory entries (all when `n <= 0`)
// in sorted name order.
pub fn (mut f MemFile) read_dir(n int) ![]DirEntry {
	f.check_open()!
	if !f.dir {
		return error('fs: `${f.name}` is not a directory')
	}
	remaining := f.entries.len - f.dir_pos
	count := if n <= 0 || n > remaining { remaining } else { n }
	mut out := f.entries[f.dir_pos..f.dir_pos + count].clone()
	f.dir_pos += count
	return out
}

// stat returns current `FileInfo` for the opened entry.
pub fn (f MemFile) stat() !FileInfo {
	if f.closed {
		return error('fs: `${f.name}` is closed')
	}
	return f.filesystem.entry_info(f.name, path.base(f.name))
}

// MemSubFS is a filesystem view rooted at a subdirectory of a `MemFS`.
pub struct MemSubFS {
	base &MemFS
	dir  string
}

fn (s MemSubFS) full(name string) !string {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	return if name == '.' { s.dir } else { s.dir + '/' + name }
}

fn (s MemSubFS) open(name string) !File {
	return s.base.open(s.full(name)!)
}

fn (s MemSubFS) read_file(name string) ![]u8 {
	return s.base.read_file(s.full(name)!)
}

fn (s MemSubFS) read_dir(name string) ![]DirEntry {
	return s.base.read_dir(s.full(name)!)
}

fn (s MemSubFS) stat(name string) !FileInfo {
	return s.base.stat(s.full(name)!)
}

fn (s MemSubFS) glob(pattern string) ![]string {
	mut matches := s.base.glob(s.full(pattern)!)!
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

fn (s MemSubFS) sub(dir string) !FS {
	if !valid_path(dir) {
		return error('fs: invalid sub path `${dir}`')
	}
	return FS(MemSubFS{
		base: s.base
		dir:  if dir == '.' { s.dir } else { s.dir + '/' + dir }
	})
}

fn (s MemSubFS) write_file(name string, data []u8) ! {
	return s.base.write_file(s.full(name)!, data)
}

fn (s MemSubFS) create(name string) !File {
	return s.base.create(s.full(name)!)
}
