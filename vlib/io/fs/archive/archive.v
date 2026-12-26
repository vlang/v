// Module archive provides read-only io.fs filesystems over ZIP and tar
// archives. Member names are slash-normalized, and entries that are absolute or
// contain '.' or '..' elements are skipped. Permission bits and modification
// times are not preserved.
module archive

import archive.tar
import compress.deflate
import compress.szip
import hash.crc32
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
// Use `zip_bytes` for an archive that is already in memory, such as an embedded one.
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

// ZIP record signatures, as they appear little-endian in an archive.
const zip_local_header_signature = u32(0x04034b50)
const zip_central_header_signature = u32(0x02014b50)
const zip_end_record_signature = u32(0x06054b50)
// zip32_sentinel marks a size, offset or count that is stored in a ZIP64 record.
const zip32_sentinel = u32(0xffffffff)

// read_zip_u16 reads a little-endian u16 at `pos`, or fails when it is past `data`.
fn read_zip_u16(data []u8, pos int) !u16 {
	if pos < 0 || pos + 2 > data.len {
		return error('archive: truncated ZIP data')
	}
	return u16(data[pos]) | (u16(data[pos + 1]) << 8)
}

// read_zip_u32 reads a little-endian u32 at `pos`, or fails when it is past `data`.
fn read_zip_u32(data []u8, pos int) !u32 {
	if pos < 0 || pos + 4 > data.len {
		return error('archive: truncated ZIP data')
	}
	return u32(data[pos]) | (u32(data[pos + 1]) << 8) | (u32(data[pos + 2]) << 16) | (u32(data[pos + 3]) << 24)
}

// find_zip_end_record returns the position of the end of central directory
// record, scanning backwards past the archive comment.
fn find_zip_end_record(data []u8) !int {
	if data.len < 22 {
		return error('archive: not a ZIP archive (too short)')
	}
	min_pos := if data.len > 22 + 0xffff { data.len - 22 - 0xffff } else { 0 }
	for i := data.len - 22; i >= min_pos; i-- {
		if read_zip_u32(data, i)! != zip_end_record_signature {
			continue
		}
		comment_len := int(read_zip_u16(data, i + 20)!)
		if i + 22 + comment_len == data.len {
			return i
		}
	}
	return error('archive: not a ZIP archive (missing end of central directory record)')
}

// zip_bytes returns a read-only filesystem over the entries of an in-memory ZIP
// archive, as needed for an embedded archive. Member names are slash-normalized
// and unsafe names are skipped. Encrypted entries, compression methods other
// than stored (0) and deflate (8), and ZIP64 records are rejected with an error.
pub fn zip_bytes(data []u8) !fs.FS {
	end := find_zip_end_record(data)!
	disk := read_zip_u16(data, end + 4)!
	directory_disk := read_zip_u16(data, end + 6)!
	if disk != 0 || directory_disk != 0 {
		return error('archive: multi-disk ZIP archives are unsupported')
	}
	entries_on_disk := read_zip_u16(data, end + 8)!
	entry_count_raw := read_zip_u16(data, end + 10)!
	entry_count := int(entry_count_raw)
	if entries_on_disk != entry_count_raw {
		return error('archive: multi-disk ZIP archives are unsupported')
	}
	directory_size := u64(read_zip_u32(data, end + 12)!)
	directory_offset := u64(read_zip_u32(data, end + 16)!)
	if entry_count == 0xffff || directory_size == u64(zip32_sentinel)
		|| directory_offset == u64(zip32_sentinel) {
		return error('archive: ZIP64 archives are unsupported')
	}
	if directory_offset > u64(end) || directory_size > u64(end) - directory_offset {
		return error('archive: invalid central directory bounds')
	}
	mut entries := map[string]ArchiveEntry{}
	mut pos := int(directory_offset)
	for _ in 0 .. entry_count {
		if read_zip_u32(data, pos)! != zip_central_header_signature {
			return error('archive: invalid central directory entry')
		}
		flags := read_zip_u16(data, pos + 8)!
		if (flags & 1) != 0 {
			return error('archive: encrypted ZIP entries are unsupported')
		}
		method := read_zip_u16(data, pos + 10)!
		if method !in [u16(0), u16(8)] {
			return error('archive: unsupported ZIP compression method ${method}')
		}
		crc := read_zip_u32(data, pos + 16)!
		compressed_size := u64(read_zip_u32(data, pos + 20)!)
		uncompressed_size := u64(read_zip_u32(data, pos + 24)!)
		name_len := int(read_zip_u16(data, pos + 28)!)
		extra_len := int(read_zip_u16(data, pos + 30)!)
		comment_len := int(read_zip_u16(data, pos + 32)!)
		local_offset := u64(read_zip_u32(data, pos + 42)!)
		if compressed_size == u64(zip32_sentinel) || uncompressed_size == u64(zip32_sentinel)
			|| local_offset == u64(zip32_sentinel) {
			return error('archive: ZIP64 archives are unsupported')
		}
		record_end := pos + 46 + name_len + extra_len + comment_len
		if record_end > data.len {
			return error('archive: truncated central directory entry')
		}
		name := data[pos + 46..pos + 46 + name_len].bytestr()
		pos = record_end
		normalized := normalize_entry(name) or { continue }
		if name.ends_with('/') {
			entries[normalized] = ArchiveEntry{
				is_dir: true
			}
			continue
		}
		if local_offset > u64(data.len) || u64(data.len) - local_offset < 30 {
			return error('archive: truncated local header')
		}
		local := int(local_offset)
		if read_zip_u32(data, local)! != zip_local_header_signature {
			return error('archive: invalid local header')
		}
		local_flags := read_zip_u16(data, local + 6)!
		if (local_flags & 1) != 0 {
			return error('archive: encrypted ZIP entries are unsupported')
		}
		if read_zip_u16(data, local + 8)! != method {
			return error('archive: inconsistent local header')
		}
		local_name_len := int(read_zip_u16(data, local + 26)!)
		local_extra_len := int(read_zip_u16(data, local + 28)!)
		data_start := local_offset + 30 + u64(local_name_len) + u64(local_extra_len)
		if data_start > u64(data.len) || compressed_size > u64(data.len) - data_start {
			return error('archive: truncated ZIP entry data')
		}
		compressed := data[int(data_start)..int(data_start + compressed_size)]
		mut decoded := []u8{}
		if method == 0 {
			if compressed_size != uncompressed_size {
				return error('archive: stored entry sizes differ')
			}
			decoded = compressed.clone()
		} else {
			if uncompressed_size > u64(max_int) {
				return error('archive: ZIP entry too large')
			}
			res := deflate.decompress_raw_bounded(compressed, int(uncompressed_size)) or {
				return error('archive: cannot decompress ZIP entry `${normalized}`: ${err.msg()}')
			}
			if res.consumed != compressed.len {
				return error('archive: compressed size mismatch for ZIP entry `${normalized}`')
			}
			decoded = res.decoded
		}
		if u64(decoded.len) != uncompressed_size {
			return error('archive: size mismatch for ZIP entry `${normalized}`')
		}
		if crc32.sum(decoded) != crc {
			return error('archive: CRC-32 mismatch for ZIP entry `${normalized}`')
		}
		entries[normalized] = ArchiveEntry{
			data: decoded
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
