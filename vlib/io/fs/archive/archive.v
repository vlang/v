// Module archive provides read-only io.fs filesystems over ZIP and tar
// archives. Member names are slash-normalized, and entries that are absolute or
// contain '.' or '..' elements are skipped. Permission bits and modification
// times are not preserved.
module archive

import archive.tar
import compress.szip
import io.fs
import os
import path

// ArchiveEntry is one file or directory read from an archive.
struct ArchiveEntry {
	is_dir bool
	data   []u8
}

// normalize_entry turns an archive member name into a valid fs path, or none
// when it is a root entry, absolute, or contains a '.' or '..' element.
fn normalize_entry(name string) ?string {
	mut normalized := name.replace('\\', '/')
	for normalized.starts_with('./') {
		normalized = normalized[2..]
	}
	normalized = normalized.trim_right('/')
	if normalized == '' || normalized == '.' || normalized.contains_u8(0) {
		return none
	}
	if !fs.valid_path(normalized) {
		return none
	}
	return normalized
}

// ReadOnlyFS hides the writable methods of the filesystem it wraps.
struct ReadOnlyFS {
	inner fs.FS
}

pub fn (r ReadOnlyFS) open(name string) !fs.File {
	return r.inner.open(name)
}

pub fn (r ReadOnlyFS) read_file(name string) ![]u8 {
	return fs.read_file(r.inner, name)
}

pub fn (r ReadOnlyFS) read_dir(name string) ![]fs.DirEntry {
	return fs.read_dir(r.inner, name)
}

pub fn (r ReadOnlyFS) stat(name string) !fs.FileInfo {
	return fs.stat(r.inner, name)
}

pub fn (r ReadOnlyFS) sub(dir string) !fs.FS {
	if dir == '.' {
		return fs.FS(r)
	}
	return fs.sub(r.inner, dir)
}

// build_fs stores `entries` in a memory filesystem and returns it read-only,
// with a directory for every path element.
fn build_fs(entries map[string]ArchiveEntry) !fs.FS {
	mut mem := fs.memfs()
	mut names := entries.keys()
	names.sort()
	for name in names {
		if entries[name].is_dir {
			mem.mkdir_all(name, os.FileMode{
				typ: .directory
			})!
		}
	}
	for name in names {
		entry := entries[name]
		if entry.is_dir {
			continue
		}
		parent := path.dir(name)
		if parent != '.' {
			mem.mkdir_all(parent, os.FileMode{
				typ: .directory
			})!
		}
		mem.write_file(name, entry.data)!
	}
	return fs.FS(ReadOnlyFS{
		inner: fs.FS(mem)
	})
}

// zip_file returns a read-only filesystem over the entries of the ZIP archive
// at `path`. Member names are slash-normalized and unsafe names are skipped.
//
// szip opens archives from disk only, so there is no `zip_bytes`; write the
// bytes to a temporary file and use `zip_file` instead.
pub fn zip_file(archive_path string) !fs.FS {
	mut entries := map[string]ArchiveEntry{}
	mut z := szip.open(archive_path, .no_compression, .read_only)!
	defer {
		z.close()
	}
	count := z.entries.len
	for i in 0 .. count {
		name := z.entries[i].name
		is_dir := z.entries[i].is_dir
		z.open_entry_by_index(i)!
		normalized := normalize_entry(name) or { continue }
		if is_dir {
			entries[normalized] = ArchiveEntry{
				is_dir: true
			}
			continue
		}
		data := z.read_entry_bytes()!
		entries[normalized] = ArchiveEntry{
			data: data
		}
	}
	return build_fs(entries)
}

// TarCollector gathers tar blocks into archive entries.
struct TarCollector {
mut:
	entries map[string]ArchiveEntry
	current string
	data    []u8
	skip    bool
}

// new_tar_collector returns an empty collector.
fn new_tar_collector() TarCollector {
	return TarCollector{
		entries: map[string]ArchiveEntry{}
	}
}

fn (mut c TarCollector) dir_block(mut read tar.Read, _size u64) {
	normalized := normalize_entry(read.get_path()) or { return }
	c.entries[normalized] = ArchiveEntry{
		is_dir: true
	}
}

fn (mut c TarCollector) file_block(mut read tar.Read, size u64) {
	c.data = []u8{}
	c.current = ''
	c.skip = true
	normalized := normalize_entry(read.get_path()) or { return }
	c.current = normalized
	c.skip = false
	if size == 0 {
		c.entries[normalized] = ArchiveEntry{}
		c.current = ''
	}
}

fn (mut c TarCollector) data_block(mut read tar.Read, data []u8, pending int) {
	if c.skip || c.current == '' {
		return
	}
	c.data << data
	if pending == 0 {
		c.entries[c.current] = ArchiveEntry{
			data: c.data
		}
		c.data = []u8{}
		c.current = ''
	}
}

fn (mut c TarCollector) other_block(mut read tar.Read, details string) {}

// tar_file returns a read-only filesystem over the entries of the tar archive
// at `path`.
pub fn tar_file(archive_path string) !fs.FS {
	data := os.read_bytes(archive_path)!
	return tar_bytes(data)
}

// tar_bytes returns a read-only filesystem over the entries of an in-memory
// tar archive. Member names are slash-normalized and unsafe names are skipped.
pub fn tar_bytes(data []u8) !fs.FS {
	if data.len % 512 != 0 {
		return error('archive: tar data is not a multiple of 512 bytes')
	}
	mut collector := new_tar_collector()
	mut untar := tar.new_untar(collector)
	_ := untar.read_all_blocks(data)!
	return build_fs(collector.entries)
}

// tar_gz_file returns a read-only filesystem over the entries of the gzip
// compressed tar archive at `path`.
pub fn tar_gz_file(archive_path string) !fs.FS {
	mut collector := new_tar_collector()
	tar.read_tar_gz_file(archive_path, collector)!
	return build_fs(collector.entries)
}

// tar_gz_bytes returns a read-only filesystem over the entries of an in-memory
// gzip compressed tar archive.
pub fn tar_gz_bytes(data []u8) !fs.FS {
	mut collector := new_tar_collector()
	mut untar := tar.new_untar(collector)
	mut decompressor := tar.new_decompressor(untar)
	_ := decompressor.read_all(data)!
	return build_fs(collector.entries)
}
