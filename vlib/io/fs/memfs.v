module fs

import io
import os
import path
import sync
import time

// MemEntry is one file or directory stored by MemFS.
struct MemEntry {
mut:
	is_dir bool
	data   []u8
	mode   os.FileMode
	mtime  i64
}

// MemStore is the tree shared by a MemFS and every filesystem derived from it.
// Its mutex guards `entries`; the store is only ever referenced, never copied.
@[heap]
struct MemStore {
mut:
	mu      sync.Mutex
	entries map[string]MemEntry
}

// MemFS is an in-memory filesystem. Copies of a MemFS share the same files, so
// a sub filesystem and its parent see each other's changes.
//
// MemFS is safe for concurrent use: every access to the shared entries is
// serialized by the store's mutex, and an operation holds it only while it
// touches the entries. A single MemFile handle is not safe to share between
// threads, because its read offset belongs to the handle; open one handle per
// thread instead.
pub struct MemFS {
mut:
	store &MemStore
}

// memfs returns an empty in-memory filesystem, rooted at '.'.
pub fn memfs() MemFS {
	return MemFS{
		store: &MemStore{
			entries: map[string]MemEntry{
				'.': MemEntry{
					is_dir: true
					mode:   memfs_mode(.directory, 0o755)
				}
			}
		}
	}
}

// new_memfs returns an empty in-memory filesystem; it is an alias for memfs.
pub fn new_memfs() MemFS {
	return memfs()
}

// memfs_mode builds an os.FileMode of type `typ` with Unix permission `bits`.
fn memfs_mode(typ os.FileType, bits u32) os.FileMode {
	return os.FileMode{
		typ:    typ
		owner:  os.FilePermission{
			read:    bits & 0o400 != 0
			write:   bits & 0o200 != 0
			execute: bits & 0o100 != 0
		}
		group:  os.FilePermission{
			read:    bits & 0o040 != 0
			write:   bits & 0o020 != 0
			execute: bits & 0o010 != 0
		}
		others: os.FilePermission{
			read:    bits & 0o004 != 0
			write:   bits & 0o002 != 0
			execute: bits & 0o001 != 0
		}
	}
}

// MemInfo is the FileInfo of a MemFS entry.
struct MemInfo {
	name_     string
	size_     u64
	mode_     os.FileMode
	mod_time_ i64
}

fn (info MemInfo) name() string {
	return info.name_
}

fn (info MemInfo) size() u64 {
	return info.size_
}

fn (info MemInfo) mode() os.FileMode {
	return info.mode_
}

fn (info MemInfo) mod_time() i64 {
	return info.mod_time_
}

fn (info MemInfo) is_dir() bool {
	return info.mode_.typ == .directory
}

// mem_info describes `entry` as a FileInfo named after the last path element.
fn mem_info(name string, entry MemEntry) MemInfo {
	return MemInfo{
		name_:     if name == '.' { '.' } else { path.base(name) }
		size_:     u64(entry.data.len)
		mode_:     entry.mode
		mod_time_: entry.mtime
	}
}

// MemFile is an open handle to a file in a MemFS.
struct MemFile {
	name string
mut:
	store  &MemStore
	offset int
	closed bool
}

fn (mut file MemFile) read(mut buf []u8) !int {
	if file.closed {
		return error('fs: file `${file.name}` is closed')
	}
	file.store.mu.lock()
	defer {
		file.store.mu.unlock()
	}
	entry := file.store.entries[file.name] or {
		return error('fs: file `${file.name}` no longer exists')
	}
	if entry.is_dir {
		return error('fs: `${file.name}` is a directory')
	}
	if file.offset >= entry.data.len {
		return io.Eof{}
	}
	n := copy(mut buf, entry.data[file.offset..])
	file.offset += n
	return n
}

fn (mut file MemFile) write(buf []u8) !int {
	if file.closed {
		return error('fs: file `${file.name}` is closed')
	}
	file.store.mu.lock()
	defer {
		file.store.mu.unlock()
	}
	mut entry := file.store.entries[file.name] or {
		return error('fs: file `${file.name}` no longer exists')
	}
	if entry.is_dir {
		return error('fs: `${file.name}` is a directory')
	}
	if file.offset > entry.data.len {
		entry.data << []u8{len: file.offset - entry.data.len}
	}
	next := file.offset + buf.len
	if next > entry.data.len {
		entry.data << []u8{len: next - entry.data.len}
	}
	for i, byte in buf {
		entry.data[file.offset + i] = byte
	}
	file.offset = next
	entry.mtime = time.now().unix()
	file.store.entries[file.name] = entry
	return buf.len
}

fn (file MemFile) stat() !FileInfo {
	file.store.mu.lock()
	defer {
		file.store.mu.unlock()
	}
	entry := file.store.entries[file.name] or {
		return error('fs: file `${file.name}` no longer exists')
	}
	return mem_info(file.name, entry)
}

fn (mut file MemFile) seek(pos i64, mode os.SeekMode) ! {
	if file.closed {
		return error('fs: file `${file.name}` is closed')
	}
	file.store.mu.lock()
	defer {
		file.store.mu.unlock()
	}
	entry := file.store.entries[file.name] or {
		return error('fs: file `${file.name}` no longer exists')
	}
	mut base := i64(0)
	match mode {
		.start {
			base = i64(0)
		}
		.current {
			base = i64(file.offset)
		}
		.end {
			base = i64(entry.data.len)
		}
	}
	next := base + pos
	if next < 0 {
		return error('fs: seek to a negative position')
	}
	file.offset = int(next)
}

fn (mut file MemFile) close() {
	file.closed = true
}

fn (m MemFS) open(name string) !File {
	if !valid_path(name) {
		return error('fs: open: invalid path `${name}`')
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	entry := m.store.entries[name] or {
		return error('fs: open `${name}`: no such file or directory')
	}
	if entry.is_dir {
		return error('fs: open `${name}`: is a directory')
	}
	return File(MemFile{
		name:  name
		store: m.store
	})
}

fn (m MemFS) read_file(name string) ![]u8 {
	if !valid_path(name) {
		return error('fs: read_file: invalid path `${name}`')
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	entry := m.store.entries[name] or {
		return error('fs: read_file `${name}`: no such file or directory')
	}
	if entry.is_dir {
		return error('fs: read_file `${name}`: is a directory')
	}
	return entry.data.clone()
}

fn (m MemFS) read_dir(name string) ![]DirEntry {
	if !valid_path(name) {
		return error('fs: read_dir: invalid path `${name}`')
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	entry := m.store.entries[name] or {
		return error('fs: read_dir `${name}`: no such file or directory')
	}
	if !entry.is_dir {
		return error('fs: read_dir `${name}`: not a directory')
	}
	prefix := if name == '.' { '' } else { name + '/' }
	mut entries := []DirEntry{}
	for key in m.store.entries.keys() {
		if key == '.' || key == name || !key.starts_with(prefix) {
			continue
		}
		if key[prefix.len..].contains('/') {
			continue
		}
		child := m.store.entries[key]
		entries << file_info_to_dir_entry(mem_info(key, child))
	}
	sort_dir_entries(mut entries)
	return entries
}

fn (m MemFS) stat(name string) !FileInfo {
	if !valid_path(name) {
		return error('fs: stat: invalid path `${name}`')
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	entry := m.store.entries[name] or {
		return error('fs: stat `${name}`: no such file or directory')
	}
	return mem_info(name, entry)
}

fn (m MemFS) sub(dir string) !FS {
	if !valid_path(dir) {
		return error('fs: sub: invalid path `${dir}`')
	}
	// sub only shares the store, but it takes the lock like every other
	// operation so it cannot interleave with a writer.
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	if dir == '.' {
		return FS(m)
	}
	return FS(SubFSImpl{
		fs:  FS(m)
		dir: dir
	})
}

// memfs_check_parent_locked verifies that the parent directory of `name`
// exists. The caller must hold `m.store.mu`.
fn (m MemFS) memfs_check_parent_locked(name string) ! {
	if name == '.' {
		return
	}
	parent := path.dir(name)
	entry := m.store.entries[parent] or {
		return error('fs: `${parent}`: no such directory')
	}
	if !entry.is_dir {
		return error('fs: `${parent}`: not a directory')
	}
}

// write_file creates or replaces the file `name` with `data`.
pub fn (mut m MemFS) write_file(name string, data []u8) ! {
	if !valid_path(name) {
		return error('fs: write_file: invalid path `${name}`')
	}
	if name == '.' {
		return error('fs: write_file: cannot write to the root directory')
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	if entry := m.store.entries[name] {
		if entry.is_dir {
			return error('fs: write_file `${name}`: is a directory')
		}
	}
	m.memfs_check_parent_locked(name)!
	m.store.entries[name] = MemEntry{
		data:  data.clone()
		mode:  memfs_mode(.regular, 0o644)
		mtime: time.now().unix()
	}
}

// mkdir_all creates `name` and any missing parent directories.
pub fn (mut m MemFS) mkdir_all(name string, mode os.FileMode) ! {
	if !valid_path(name) {
		return error('fs: mkdir_all: invalid path `${name}`')
	}
	if name == '.' {
		return
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	bits := mode.bitmask()
	mut current := ''
	for part in name.split('/') {
		current = if current == '' { part } else { current + '/' + part }
		if entry := m.store.entries[current] {
			if !entry.is_dir {
				return error('fs: mkdir_all `${current}`: not a directory')
			}
			continue
		}
		permissions := if bits == 0 { u32(0o755) } else { bits }
		m.store.entries[current] = MemEntry{
			is_dir: true
			mode:   memfs_mode(.directory, permissions)
			mtime:  time.now().unix()
		}
	}
}

// remove removes a file or an empty directory.
pub fn (mut m MemFS) remove(name string) ! {
	if !valid_path(name) {
		return error('fs: remove: invalid path `${name}`')
	}
	if name == '.' {
		return error('fs: remove `.`: operation not permitted')
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	entry := m.store.entries[name] or {
		return error('fs: remove `${name}`: no such file or directory')
	}
	if entry.is_dir {
		for key in m.store.entries.keys() {
			if key.starts_with(name + '/') {
				return error('fs: remove `${name}`: directory not empty')
			}
		}
	}
	m.store.entries.delete(name)
}

// remove_all removes `name` and everything below it; a missing path is not an error.
pub fn (mut m MemFS) remove_all(name string) ! {
	if !valid_path(name) {
		return error('fs: remove_all: invalid path `${name}`')
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	if name == '.' {
		for key in m.store.entries.keys() {
			if key != '.' {
				m.store.entries.delete(key)
			}
		}
		return
	}
	if name in m.store.entries {
		m.store.entries.delete(name)
	}
	for key in m.store.entries.keys() {
		if key.starts_with(name + '/') {
			m.store.entries.delete(key)
		}
	}
}

// rename moves `old` to `new`. The destination must not exist yet.
pub fn (mut m MemFS) rename(old string, new string) ! {
	if !valid_path(old) {
		return error('fs: rename: invalid path `${old}`')
	}
	if !valid_path(new) {
		return error('fs: rename: invalid path `${new}`')
	}
	if old == '.' || new == '.' {
		return error('fs: rename: cannot rename the root directory')
	}
	if old == new {
		return
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	entry := m.store.entries[old] or {
		return error('fs: rename `${old}`: no such file or directory')
	}
	if new.starts_with(old + '/') {
		return error('fs: rename `${old}` to `${new}`: invalid argument')
	}
	if new in m.store.entries {
		return error('fs: rename `${new}`: file exists')
	}
	m.memfs_check_parent_locked(new)!
	m.store.entries[new] = entry
	m.store.entries.delete(old)
	for key in m.store.entries.keys() {
		if key.starts_with(old + '/') {
			moved := new + key[old.len..]
			m.store.entries[moved] = m.store.entries[key]
			m.store.entries.delete(key)
		}
	}
}

// create creates or truncates the file `name` and returns a handle to it.
// The handle implements io.Writer as well as the File interface.
pub fn (mut m MemFS) create(name string) !File {
	if !valid_path(name) {
		return error('fs: create: invalid path `${name}`')
	}
	if name == '.' {
		return error('fs: create: cannot create the root directory')
	}
	m.store.mu.lock()
	defer {
		m.store.mu.unlock()
	}
	if entry := m.store.entries[name] {
		if entry.is_dir {
			return error('fs: create `${name}`: is a directory')
		}
	}
	m.memfs_check_parent_locked(name)!
	m.store.entries[name] = MemEntry{
		mode:  memfs_mode(.regular, 0o644)
		mtime: time.now().unix()
	}
	return File(MemFile{
		name:  name
		store: m.store
	})
}
