module fs

import io
import os
import path

// OsFileInfo implements `FileInfo` from an `os.Stat` result.
pub struct OsFileInfo {
pub:
	path_ string
	stat_ os.Stat
}

// name returns the base name of the entry.
pub fn (info OsFileInfo) name() string {
	mut p := info.path_
	$if windows {
		p = p.replace('\\', '/')
	}
	return path.base(p)
}

// size returns the size in bytes reported by `os.Stat`.
pub fn (info OsFileInfo) size() u64 {
	return info.stat_.size
}

// mode returns the file type and permissions reported by `os.Stat`.
pub fn (info OsFileInfo) mode() os.FileMode {
	return info.stat_.get_mode()
}

// mod_time returns the modification time reported by `os.Stat`.
pub fn (info OsFileInfo) mod_time() i64 {
	return info.stat_.mtime
}

// is_dir reports whether the entry is a directory.
pub fn (info OsFileInfo) is_dir() bool {
	return info.mode().typ == .directory
}

// OsFile adapts an `os.File` to `fs.File` by providing `stat() !FileInfo` and
// `close()`, with an optional path for `stat` and `read_dir`. It also bridges
// the legacy `os.Eof`/void-flush signatures of `os.File` to the unified io
// interfaces (`Reader`, `Writer`, `Seeker`, `RandomReader`, `RandomWriter`,
// `Peeker`, `ByteReader`, `StringWriter`, `Flusher`, `Closer`). `os.File`
// itself is left unchanged.
pub struct OsFile {
	path_ string
	file  os.File
mut:
	dir_entries []DirEntry
	dir_pos     int
	dir_loaded  bool
}

// os_file_from_path opens `path` read-only and wraps the handle in an `OsFile`
// that can also stat and list that path. For a directory, no `os.File` handle
// is opened (Windows cannot open directories with `os.open_file`); `stat` and
// `read_dir` still work, while `read` returns a not-opened error.
pub fn os_file_from_path(file_path string) !OsFile {
	if !valid_path(file_path) {
		return error('fs: invalid path `${file_path}`')
	}
	if os.is_dir(file_path) {
		return OsFile{
			path_: file_path
		}
	}
	f := os.open_file(file_path, 'r')!
	return OsFile{
		path_: file_path
		file:  f
	}
}

// os_file wraps an already opened `os.File`. Because `os.File` does not expose
// its path, the resulting `OsFile` has no path for `stat` or `read_dir`;
// use `os_file_at` when the path is known.
pub fn os_file(f os.File) OsFile {
	return OsFile{
		file: f
	}
}

// os_file_at wraps an already opened `os.File` together with its path so that
// `stat` and `read_dir` can resolve it.
pub fn os_file_at(f os.File, file_path string) OsFile {
	return OsFile{
		path_: file_path
		file:  f
	}
}

// read reads from the underlying `os.File`, translating `os.Eof` to `io.Eof`
// so callers can use it through `io.Reader` helpers uniformly.
pub fn (mut f OsFile) read(mut buf []u8) !int {
	return f.file.read(mut buf) or {
		if err is os.Eof {
			return io.Eof{}
		}
		return err
	}
}

// write writes `buf` through the underlying `os.File` and returns the count.
pub fn (mut f OsFile) write(buf []u8) !int {
	return f.file.write(buf)
}

// write_string writes `s` through the underlying `os.File` and returns the
// number of UTF-8 bytes written.
pub fn (mut f OsFile) write_string(s string) !int {
	return f.file.write_string(s)
}

// write_to writes `buf` at `pos` without moving the sequential cursor.
// unsafe obtains a mutable view of the wrapped handle because
// io.RandomWriter's receiver is immutable.
pub fn (f &OsFile) write_to(pos u64, buf []u8) !int {
	mut handle := unsafe { &f.file }
	return handle.write_to(pos, buf)
}

// read_from reads up to `buf.len` bytes at `pos` without moving the sequential
// cursor, returning 0 at or past the end of the file.
// unsafe obtains a mutable view of the wrapped handle because
// io.RandomReader's receiver is immutable.
pub fn (f &OsFile) read_from(pos u64, mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	mut handle := unsafe { &f.file }
	saved := handle.tell() or { return err }
	handle.seek(i64(pos), .start) or { return err }
	n := handle.read(mut buf) or {
		handle.seek(saved, .start) or {}
		if err is os.Eof {
			return 0
		}
		return err
	}
	handle.seek(saved, .start) or { return err }
	return n
}

// peek returns up to `n` bytes from the current cursor without advancing it;
// it errors only for negative `n`.
pub fn (mut f OsFile) peek(n int) ![]u8 {
	if n < 0 {
		return error('fs: negative peek count for OsFile')
	}
	if n == 0 {
		return []u8{}
	}
	saved := f.file.tell() or { return err }
	mut out := []u8{len: n}
	read := f.read(mut out) or {
		f.file.seek(saved, .start) or {}
		return err
	}
	f.file.seek(saved, .start) or { return err }
	return out[..read].clone()
}

// read_byte consumes the next byte from the underlying `os.File`, returning
// `io.Eof` at end of file.
pub fn (mut f OsFile) read_byte() !u8 {
	mut b := [u8(0)]
	f.read(mut b)!
	return b[0]
}

// flush forwards buffered bytes in the underlying `os.File`, adapting its
// void-returning flush to the `io.Flusher` contract.
pub fn (mut f OsFile) flush() ! {
	f.file.flush()
}

// seek repositions the underlying `os.File`.
pub fn (mut f OsFile) seek(pos i64, mode io.SeekMode) ! {
	f.file.seek(pos, mode)!
}

// stat returns `FileInfo` for the wrapped path via `os.stat`.
pub fn (f OsFile) stat() !FileInfo {
	if f.path_ == '' {
		return error('fs: OsFile has no path for stat')
	}
	st := os.stat(f.path_)!
	return OsFileInfo{
		path_: f.path_
		stat_: st
	}
}

// read_dir returns up to `n` remaining directory entries (all when `n <= 0`),
// sorted by name, using `os.ls` and `os.lstat`.
pub fn (mut f OsFile) read_dir(n int) ![]DirEntry {
	if f.path_ == '' {
		return error('fs: OsFile has no path for read_dir')
	}
	if !f.dir_loaded {
		mut names := os.ls(f.path_)!
		names.sort()
		for name in names {
			full := if f.path_ == '.' { name } else { f.path_ + '/' + name }
			st := os.lstat(full)!
			f.dir_entries << file_info_to_dir_entry(OsFileInfo{
				path_: full
				stat_: st
			})
		}
		f.dir_loaded = true
	}
	remaining := f.dir_entries.len - f.dir_pos
	count := if n <= 0 || n > remaining { remaining } else { n }
	mut out := f.dir_entries[f.dir_pos..f.dir_pos + count].clone()
	f.dir_pos += count
	return out
}

// close closes the underlying `os.File`.
pub fn (mut f OsFile) close() {
	f.file.close()
}
