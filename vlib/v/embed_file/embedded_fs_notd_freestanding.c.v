module embed_file

import hash.fnv1a
import io
import io.fs
import os
import path

// embedded_mode returns the read-only permissions of an embedded entry.
// Nothing in an EmbeddedFS can be modified, so files are read-only and
// directories are also executable, as in Go's embed package.
fn embedded_mode(is_dir bool) os.FileMode {
	read := os.FilePermission{
		read: true
	}
	if is_dir {
		exec := os.FilePermission{
			read:    true
			execute: true
		}
		return os.FileMode{
			typ:    .directory
			owner:  exec
			group:  exec
			others: exec
		}
	}
	return os.FileMode{
		typ:    .regular
		owner:  read
		group:  read
		others: read
	}
}

// EmbeddedFileInfo describes one entry of an EmbeddedFS.
// Its modification time is always 0, so builds stay reproducible.
struct EmbeddedFileInfo {
	name_   string
	size_   u64
	mode_   os.FileMode
	is_dir_ bool
}

fn (info EmbeddedFileInfo) name() string {
	return info.name_
}

fn (info EmbeddedFileInfo) size() u64 {
	return info.size_
}

fn (info EmbeddedFileInfo) mode() os.FileMode {
	return info.mode_
}

fn (info EmbeddedFileInfo) mod_time() i64 {
	return 0
}

fn (info EmbeddedFileInfo) is_dir() bool {
	return info.is_dir_
}

fn embedded_file_info(name string, size int) EmbeddedFileInfo {
	return EmbeddedFileInfo{
		name_: path.base(name)
		size_: u64(size)
		mode_: embedded_mode(false)
	}
}

fn embedded_dir_info(name string) EmbeddedFileInfo {
	return EmbeddedFileInfo{
		name_:   path.base(name)
		mode_:   embedded_mode(true)
		is_dir_: true
	}
}

// EmbeddedFileHandle reads one file or directory of an EmbeddedFS.
// A handle keeps its own copy of the file descriptor, so a development build
// that reloads a file from disk owns the reloaded buffer and frees it on close,
// instead of sharing a lazily filled cache between readers.
struct EmbeddedFileHandle {
mut:
	file       EmbedFileData
	info       EmbeddedFileInfo
	entries    []fs.DirEntry
	offset     int
	is_dir     bool
	was_loaded bool
}

fn (mut handle EmbeddedFileHandle) read(mut buf []u8) !int {
	if handle.is_dir {
		return io.Eof{}
	}
	payload := handle.file.data()
	remaining := handle.file.len - handle.offset
	if remaining <= 0 {
		return io.Eof{}
	}
	n := if buf.len < remaining { buf.len } else { remaining }
	if n > 0 {
		unsafe {
			// The payload lives for the whole program, or for this handle.
			vmemcpy(buf.data, payload + handle.offset, n)
		}
	}
	handle.offset += n
	return n
}

fn (mut handle EmbeddedFileHandle) read_at(mut buf []u8, offset i64) !int {
	if handle.is_dir {
		return error('fs: cannot read a directory at an offset')
	}
	if offset < 0 {
		return error('fs: negative read offset')
	}
	payload := handle.file.data()
	if offset >= i64(handle.file.len) {
		return io.Eof{}
	}
	remaining := handle.file.len - int(offset)
	n := if buf.len < remaining { buf.len } else { remaining }
	if n > 0 {
		unsafe {
			// The payload lives for the whole program, or for this handle.
			vmemcpy(buf.data, payload + int(offset), n)
		}
	}
	return n
}

fn (mut handle EmbeddedFileHandle) seek(pos i64, mode os.SeekMode) ! {
	if handle.is_dir {
		return error('fs: cannot seek a directory')
	}
	base := match mode {
		.start { i64(0) }
		.current { i64(handle.offset) }
		.end { i64(handle.file.len) }
	}
	next := base + pos
	if next < 0 {
		return error('fs: cannot seek before the start of the file')
	}
	handle.offset = int(next)
}

fn (handle EmbeddedFileHandle) stat() !fs.FileInfo {
	return fs.FileInfo(EmbeddedFileInfo{
		name_:   handle.info.name_
		size_:   if handle.is_dir { u64(0) } else { u64(handle.file.len) }
		mode_:   handle.info.mode_
		is_dir_: handle.is_dir
	})
}

fn (mut handle EmbeddedFileHandle) read_dir(n int) ![]fs.DirEntry {
	if !handle.is_dir {
		return error('fs: not a directory')
	}
	start := handle.offset
	end := if n <= 0 || start + n >= handle.entries.len { handle.entries.len } else { start + n }
	handle.offset = end
	return handle.entries[start..end].clone()
}

fn (mut handle EmbeddedFileHandle) close() {
	// Only a buffer that this handle loaded is owned by it: if the descriptor
	// already carried data, it shares the compiled-in bytes or another owner's
	// buffer. Anything loaded through this handle since open is its own,
	// including a decompressed payload, which does not set the ownership flag.
	if !handle.was_loaded && handle.file.uncompressed != unsafe { nil } {
		unsafe {
			free(handle.file.uncompressed)
		}
		handle.file.uncompressed = unsafe { &u8(nil) }
		handle.file.free_uncompressed = false
	}
}

// open_file returns a handle for the embedded file `name`.
fn (ef EmbeddedFS) open_file(name string) !EmbeddedFileHandle {
	index := ef.file_index(name)
	if index < 0 {
		return error('fs: `${name}` is not an embedded file')
	}
	file := ef.files[index].file
	return EmbeddedFileHandle{
		file:       file
		info:       embedded_file_info(name, file.len)
		was_loaded: file.uncompressed != unsafe { nil }
	}
}

// dir_entries builds the immediate entries of the embedded directory `name`.
fn (ef EmbeddedFS) dir_entries(name string) []fs.DirEntry {
	mut entries := []fs.DirEntry{}
	for child in ef.child_names(name) {
		if child.is_dir {
			entries << fs.file_info_to_dir_entry(embedded_dir_info(child.name))
			continue
		}
		child_path := if name == '.' { child.name } else { name + '/' + child.name }
		entries << fs.file_info_to_dir_entry(embedded_file_info(child.name, ef.file_size(child_path)))
	}
	return entries
}

fn (ef EmbeddedFS) open_dir(name string) EmbeddedFileHandle {
	return EmbeddedFileHandle{
		info:    embedded_dir_info(name)
		entries: ef.dir_entries(name)
		is_dir:  true
	}
}

// open opens `name`, which must be a valid slash-separated path.
pub fn (ef EmbeddedFS) open(name string) !fs.File {
	if !fs.valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	if ef.file_index(name) >= 0 {
		return fs.File(ef.open_file(name)!)
	}
	if ef.dir_exists(name) {
		return fs.File(ef.open_dir(name))
	}
	return error('fs: file does not exist: `${name}`')
}

pub fn (ef EmbeddedFS) read_file(name string) ![]u8 {
	mut handle := ef.open_file(name)!
	payload := handle.file.data()
	defer {
		handle.close()
	}
	unsafe {
		return memdup(payload, handle.file.len).vbytes(handle.file.len)
	}
}

pub fn (ef EmbeddedFS) read_dir(name string) ![]fs.DirEntry {
	if !fs.valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	if !ef.dir_exists(name) {
		return error('fs: not a directory: `${name}`')
	}
	return ef.dir_entries(name)
}

pub fn (ef EmbeddedFS) stat(name string) !fs.FileInfo {
	if !fs.valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	index := ef.file_index(name)
	if index >= 0 {
		return fs.FileInfo(embedded_file_info(name, ef.files[index].file.len))
	}
	if ef.dir_exists(name) {
		return fs.FileInfo(embedded_dir_info(name))
	}
	return error('fs: file does not exist: `${name}`')
}

// embed_pattern_has_meta reports whether `pattern` contains a glob metacharacter.
fn embed_pattern_has_meta(pattern string) bool {
	for c in pattern {
		if c in [`*`, `?`, `[`, `\\`] {
			return true
		}
	}
	return false
}

// glob_walk expands `pattern` over the embedded tree, matching one pattern
// element at a time like `fs.glob`, so a `*` never crosses a `/`.
fn (ef EmbeddedFS) glob_walk(pattern string) ![]string {
	if !embed_pattern_has_meta(pattern) {
		fs.stat(ef, pattern) or { return []string{} }
		return [pattern]
	}
	split_dir, file := path.split(pattern)
	dir := if split_dir == '' { '.' } else { split_dir[..split_dir.len - 1] }
	mut matches := []string{}
	if embed_pattern_has_meta(dir) {
		for sub_dir in ef.glob_walk(dir)! {
			matches << ef.glob_walk(path.join(sub_dir, file))!
		}
	} else {
		for entry in ef.read_dir(dir) or { return []string{} } {
			if path.match(file, entry.name())! {
				matches << path.join(dir, entry.name())
			}
		}
	}
	matches.sort()
	return matches
}

pub fn (ef EmbeddedFS) glob(pattern string) ![]string {
	if !fs.valid_path(pattern) {
		return error('fs: invalid glob pattern `${pattern}`')
	}
	return ef.glob_walk(pattern)
}

pub fn (ef EmbeddedFS) sub(dir string) !fs.FS {
	if !fs.valid_path(dir) {
		return error('fs: invalid sub path `${dir}`')
	}
	if !ef.dir_exists(dir) {
		return error('fs: not a directory: `${dir}`')
	}
	if dir == '.' {
		return fs.FS(ef)
	}
	mut files := []EmbeddedFile{cap: ef.files.len}
	for file in ef.files {
		if file.name.starts_with(dir + '/') {
			files << EmbeddedFile{
				name: file.name[dir.len + 1..]
				file: file.file
				hash: file.hash
			}
		}
	}
	// The live rules are relative to the old root; rebase them on `dir`.
	mut rules := []EmbedRule{}
	for rule in ef.rules {
		if rule.prefix == '' || rule.prefix == '.' {
			rules << rule
		} else if rule.prefix == dir {
			rules << EmbedRule{
				prefix:  '.'
				pattern: rule.pattern
			}
		} else if rule.prefix.starts_with(dir + '/') {
			rules << EmbedRule{
				prefix:  rule.prefix[dir.len + 1..]
				pattern: rule.pattern
			}
		}
	}
	return fs.FS(EmbeddedFS{
		root:        path.join(ef.root, dir)
		aroot:       if ef.aroot == '' { '' } else { os.join_path_single(ef.aroot, dir) }
		files:       files
		include_all: ef.include_all
		rules:       rules
	})
}

// LiveEmbeddedFS is the development view returned by EmbeddedFS.live: every
// operation rescans the source directory, so added and removed files appear
// without a rebuild.
struct LiveEmbeddedFS {
	root EmbeddedFS
}

fn embedded_live_hidden_ok(name string, include_all bool) bool {
	if include_all {
		return true
	}
	for part in name.split('/') {
		if part.starts_with('.') || part.starts_with('_') {
			return false
		}
	}
	return true
}

fn embedded_live_glob_parts_match(pattern []string, pi int, name []string, ni int) bool {
	if pi == pattern.len {
		return ni == name.len
	}
	if pattern[pi] == '**' {
		for skip := 0; ni + skip <= name.len; skip++ {
			if embedded_live_glob_parts_match(pattern, pi + 1, name, ni + skip) {
				return true
			}
		}
		return false
	}
	if ni >= name.len {
		return false
	}
	if !path.match(pattern[pi], name[ni]) or { return false } {
		return false
	}
	return embedded_live_glob_parts_match(pattern, pi + 1, name, ni + 1)
}

// embedded_live_pattern_matches mirrors the compiler's `embed_pattern_matches`: a whole
// `**` element matches any number of elements, and a pattern naming a directory
// matches everything below it.
fn embedded_live_pattern_matches(pattern string, name string) bool {
	if pattern == '' {
		return true
	}
	name_parts := name.split('/')
	if embedded_live_glob_parts_match(pattern.split('/'), 0, name_parts, 0) {
		return true
	}
	return embedded_live_glob_parts_match((pattern + '/**').split('/'), 0, name_parts, 0)
}

fn (ef EmbeddedFS) embedded_live_matches(name string) bool {
	if !embedded_live_hidden_ok(name, ef.include_all) {
		return false
	}
	if ef.rules.len == 0 {
		return true
	}
	for rule in ef.rules {
		rest := if rule.prefix == '' || rule.prefix == '.' {
			name
		} else if name.starts_with(rule.prefix + '/') {
			name[rule.prefix.len + 1..]
		} else {
			continue
		}
		if embedded_live_pattern_matches(rule.pattern, rest) {
			return true
		}
	}
	return false
}

// snapshot rescans the source tree of `root`, keeping only the files its
// embedded rules select. The bytes are ordinary GC managed buffers, so a
// snapshot can be dropped at any time.
fn (l LiveEmbeddedFS) snapshot() EmbeddedFS {
	if l.root.aroot == '' {
		return l.root
	}
	mut files := []EmbeddedFile{}
	l.collect_live(mut files, '.')
	files.sort(a.name < b.name)
	return EmbeddedFS{
		root:        l.root.root
		aroot:       l.root.aroot
		files:       files
		include_all: l.root.include_all
		rules:       l.root.rules.clone()
	}
}

// collect_live adds the regular files below `rel_dir` that the live rules
// select. It uses lstat, so a symbolic link is never followed.
fn (l LiveEmbeddedFS) collect_live(mut files []EmbeddedFile, rel_dir string) {
	full_dir := if rel_dir == '.' { l.root.aroot } else { os.join_path(l.root.aroot, rel_dir) }
	names := os.ls(full_dir) or { return }
	for name in names {
		rel := if rel_dir == '.' { name } else { rel_dir + '/' + name }
		full := os.join_path(full_dir, name)
		st := os.lstat(full) or { continue }
		typ := st.get_filetype()
		if typ == .directory {
			l.collect_live(mut files, rel)
			continue
		}
		if typ != .regular || !l.root.embedded_live_matches(rel) {
			continue
		}
		data := os.read_bytes(full) or { continue }
		files << EmbeddedFile{
			name: rel
			file: EmbedFileData{
				path:         rel
				apath:        full
				len:          data.len
				uncompressed: data.data
			}
			hash: fnv1a.sum64(data)
		}
	}
}

pub fn (l LiveEmbeddedFS) open(name string) !fs.File {
	return l.snapshot().open(name)
}

pub fn (l LiveEmbeddedFS) read_file(name string) ![]u8 {
	return l.snapshot().read_file(name)
}

pub fn (l LiveEmbeddedFS) read_dir(name string) ![]fs.DirEntry {
	return l.snapshot().read_dir(name)
}

pub fn (l LiveEmbeddedFS) stat(name string) !fs.FileInfo {
	return l.snapshot().stat(name)
}

pub fn (l LiveEmbeddedFS) sub(dir string) !fs.FS {
	return l.snapshot().sub(dir)
}

// live returns a view of ef that rescans its source directory on every use, so
// files added, changed or removed since the build appear during development.
// A build with no source directory, like `-prod`, gets ef unchanged.
pub fn (ef EmbeddedFS) live() fs.FS {
	if ef.aroot == '' {
		return fs.FS(ef)
	}
	return fs.FS(LiveEmbeddedFS{
		root: ef
	})
}
