module fs

import io
import os

// DirFS is a filesystem view of a directory on the host.
struct DirFS {
	root string
}

// dir returns a filesystem rooted at the host directory `root`, like Go's
// `os.DirFS`. Names are slash-separated and must pass `valid_path`, so a caller
// cannot escape `root` with `..`. It is the disk side of a program that can also
// run over an EmbeddedFS or an in-memory filesystem.
pub fn dir(root string) FS {
	return FS(DirFS{
		root: root
	})
}

fn (d DirFS) full_path(name string) !string {
	if !valid_path(name) {
		return error('fs: invalid path `${name}`')
	}
	if name == '.' {
		return d.root
	}
	return os.join_path(d.root, name)
}

// DirFile is one open entry of a DirFS.
struct DirFile {
mut:
	file       os.File
	has_file   bool
	path       string
	is_dir     bool
	entries    []DirEntry
	dir_offset int = -1
}

fn (mut f DirFile) read(mut buf []u8) !int {
	if f.is_dir {
		return io.Eof{}
	}
	return f.file.read(mut buf)
}

fn (f DirFile) stat() !FileInfo {
	st := if f.has_file { f.file.stat()! } else { os.stat(f.path)! }
	return dir_file_info(f.path, st)
}

fn (mut f DirFile) close() {
	if f.has_file {
		f.file.close()
	}
}

fn (mut f DirFile) read_dir(n int) ![]DirEntry {
	if !f.is_dir {
		return error('fs: not a directory')
	}
	// Snapshot the sorted listing at the first read so the cursor belongs
	// to this handle and later changes cannot shift entries between pages.
	if f.dir_offset < 0 {
		f.entries = dir_entries(f.path)!
		f.dir_offset = 0
	}
	start := f.dir_offset
	remaining := f.entries.len - start
	if n > 0 && remaining == 0 {
		return io.Eof{}
	}
	f.dir_offset += if n <= 0 || n >= remaining { remaining } else { n }
	return f.entries[start..f.dir_offset]
}

// DirFileInfo is the FileInfo of one entry of a DirFS.
struct DirFileInfo {
	name_   string
	size_   u64
	mode_   os.FileMode
	mtime   i64
	is_dir_ bool
}

fn (info DirFileInfo) name() string {
	return info.name_
}

fn (info DirFileInfo) size() u64 {
	return info.size_
}

fn (info DirFileInfo) mode() os.FileMode {
	return info.mode_
}

fn (info DirFileInfo) mod_time() i64 {
	return info.mtime
}

fn (info DirFileInfo) is_dir() bool {
	return info.is_dir_
}

fn dir_file_info(full_path string, st os.Stat) FileInfo {
	mode := st.get_mode()
	is_dir := mode.typ == .directory
	return FileInfo(DirFileInfo{
		name_:   os.base(full_path)
		size_:   if is_dir { u64(0) } else { st.size }
		mode_:   mode
		mtime:   st.mtime
		is_dir_: is_dir
	})
}

fn dir_entries(full_path string) ![]DirEntry {
	names := os.ls(full_path)!
	mut entries := []DirEntry{cap: names.len}
	for name in names {
		child := os.join_path(full_path, name)
		$if windows {
			// Windows lstat follows existing links and can miss dangling directory links.
			if os.is_link(child) {
				entries << file_info_to_dir_entry(DirFileInfo{
					name_: name
					mode_: os.FileMode{ typ: .symbolic_link }
				})
				continue
			}
		}
		st := os.lstat(child) or { continue }
		mode := st.get_mode()
		entries << file_info_to_dir_entry(DirFileInfo{
			name_:   name
			size_:   if mode.typ == .directory { u64(0) } else { st.size }
			mode_:   mode
			mtime:   st.mtime
			is_dir_: mode.typ == .directory
		})
	}
	entries.sort(a.name() < b.name())
	return entries
}

fn (d DirFS) open(name string) !File {
	full := d.full_path(name)!
	st := os.stat(full)!
	mode := st.get_mode()
	if mode.typ == .directory {
		return File(DirFile{
			path:   full
			is_dir: true
		})
	}
	file := os.open(full)!
	return File(DirFile{
		file:     file
		has_file: true
		path:     full
	})
}

fn (d DirFS) read_file(name string) ![]u8 {
	full := d.full_path(name)!
	if os.is_dir(full) {
		return error('fs: is a directory: `${name}`')
	}
	return os.read_bytes(full)
}

fn (d DirFS) read_dir(name string) ![]DirEntry {
	full := d.full_path(name)!
	if !os.is_dir(full) {
		return error('fs: not a directory: `${name}`')
	}
	return dir_entries(full)
}

fn (d DirFS) stat(name string) !FileInfo {
	full := d.full_path(name)!
	st := os.stat(full)!
	return dir_file_info(full, st)
}

fn (d DirFS) sub(subdir string) !FS {
	full := d.full_path(subdir)!
	if !os.is_dir(full) {
		return error('fs: not a directory: `${subdir}`')
	}
	return FS(DirFS{
		root: full
	})
}
