// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

// zip reads and writes in-memory ZIP archives (PKWARE APPNOTE) using Store and
// Deflate. Reading parses the central directory and validates entry paths and
// declared sizes before any decompression takes place.
module zip

import compress.deflate
import encoding.binary
import hash.crc32

const local_header_sig = u32(0x04034b50)
const central_header_sig = u32(0x02014b50)
const eocd_sig = u32(0x06054b50)
const zip64_eocd_sig = u32(0x06064b50)
const zip64_locator_sig = u32(0x07064b50)
const u16_max = u16(0xffff)
const u32_max = u32(0xffffffff)

// Limits bounds the work a ZIP reader performs on untrusted input.
// The ratio check only applies to entries with at least `min_ratio_input`
// compressed bytes, because very small highly compressible payloads naturally
// have large ratios.
pub struct Limits {
pub mut:
	max_entry_size  u64 = 256 * 1024 * 1024
	max_total_size  u64 = 1 << 30
	max_ratio       u64 = 200
	min_ratio_input u64 = 4096
	max_entries     int = 100_000
	max_name_len    int = 4096
}

// Method is the compression method stored in a ZIP entry.
pub enum Method {
	store   = 0
	deflate = 8
}

// Entry describes one record in a ZIP central directory.
pub struct Entry {
pub:
	name              string
	method            Method
	flags             u16
	crc32             u32
	compressed_size   u64
	uncompressed_size u64
	local_offset      u64
	is_dir            bool
}

// Archive holds a validated view over the bytes of a ZIP archive.
pub struct Archive {
	data         []u8
	entries_list []Entry
	by_name      map[string]int
	limits       Limits
}

// WriteEntry is the input to `write` for a single uncompressed file.
pub struct WriteEntry {
pub:
	name string
	data []u8
}

// Writer assembles a ZIP archive in memory.
pub struct Writer {
pub mut:
	method Method = .deflate
mut:
	buf     []u8
	entries []Entry
	limits  Limits
}

// validate_entry_path checks an archive name for traversal and returns its
// canonical slash-separated form, keeping a trailing slash for directories.
// Absolute paths, `..` components, NUL bytes and Windows drive names or
// alternate data streams are rejected.
pub fn validate_entry_path(name string) !string {
	if name == '' {
		return error('zip: empty entry name')
	}
	if name.contains('\x00') {
		return error('zip: entry name contains a NUL byte')
	}
	normalized := name.replace('\\', '/')
	if normalized.starts_with('/') {
		return error('zip: absolute entry path "${name}"')
	}
	mut parts := []string{}
	for part in normalized.split('/') {
		if part == '' || part == '.' {
			continue
		}
		if part == '..' {
			return error('zip: entry path "${name}" escapes the destination')
		}
		if part.contains(':') {
			return error('zip: entry path "${name}" contains a colon')
		}
		$if windows {
			if part.ends_with(' ') || part.ends_with('.') {
				return error('zip: entry path "${name}" has a trailing space or dot')
			}
			stem := part.split('.')[0].trim_right(' ').to_upper()
			if stem in ['CON', 'PRN', 'AUX', 'NUL', 'COM1', 'COM2', 'COM3', 'COM4', 'COM5', 'COM6',
				'COM7', 'COM8', 'COM9', 'LPT1', 'LPT2', 'LPT3', 'LPT4', 'LPT5', 'LPT6', 'LPT7',
				'LPT8', 'LPT9'] {
				return error('zip: entry path "${name}" names a reserved Windows device')
			}
		}
		parts << part
	}
	if parts.len == 0 {
		return error('zip: entry path "${name}" has no name')
	}
	mut canonical := parts.join('/')
	if normalized.ends_with('/') {
		canonical += '/'
	}
	return canonical
}

fn validate_limits(limits Limits) ! {
	if limits.max_entry_size == 0 || limits.max_total_size == 0 || limits.max_entries <= 0
		|| limits.max_name_len <= 0 {
		return error('zip: limits must be positive')
	}
	if limits.max_entry_size > max_int {
		return error('zip: max_entry_size exceeds the addressable range')
	}
}

// reader parses `data` as a ZIP archive with default limits.
pub fn reader(data []u8) !Archive {
	return reader_with_limits(data, Limits{})
}

// reader_with_limits parses `data` as a ZIP archive using `limits`.
// Paths, sizes and compression ratios are validated for every central
// directory entry; the entry payloads are decompressed on demand by `extract`.
pub fn reader_with_limits(data []u8, limits Limits) !Archive {
	validate_limits(limits)!
	cd_offset, cd_size, total_entries := find_central_directory(data)!
	if total_entries > u64(limits.max_entries) {
		return error('zip: too many entries (limit ${limits.max_entries})')
	}
	cd_end := checked_add_int(cd_offset, cd_size, data.len)!
	mut entries_list := []Entry{cap: int(total_entries)}
	mut by_name := map[string]int{}
	mut total_uncompressed := u64(0)
	mut offset := cd_offset
	for i := u64(0); i < total_entries; i++ {
		if offset + 46 > cd_end || offset + 46 > data.len {
			return error('zip: truncated central directory header')
		}
		pos := int(offset)
		if binary.little_endian_u32_at(data, pos) != central_header_sig {
			return error('zip: bad central directory signature at ${offset}')
		}
		flags := binary.little_endian_u16_at(data, pos + 8)
		method := binary.little_endian_u16_at(data, pos + 10)
		crc := binary.little_endian_u32_at(data, pos + 16)
		mut compressed_size := u64(binary.little_endian_u32_at(data, pos + 20))
		mut uncompressed_size := u64(binary.little_endian_u32_at(data, pos + 24))
		name_len := int(binary.little_endian_u16_at(data, pos + 28))
		extra_len := int(binary.little_endian_u16_at(data, pos + 30))
		comment_len := int(binary.little_endian_u16_at(data, pos + 32))
		mut local_offset := u64(binary.little_endian_u32_at(data, pos + 42))
		header_end := pos + 46 + name_len + extra_len + comment_len
		if header_end > data.len {
			return error('zip: truncated central directory entry')
		}
		if header_end > cd_end {
			return error('zip: central directory entry exceeds the directory size')
		}
		name_pos := pos + 46
		if name_len > limits.max_name_len {
			return error('zip: entry name is too long (limit ${limits.max_name_len})')
		}
		raw_name := data[name_pos..name_pos + name_len].bytestr()
		name := validate_entry_path(raw_name)!
		if flags & 1 != 0 || flags & 0x40 != 0 {
			return error('zip: encrypted entry "${name}" is not supported')
		}
		if method != u16(Method.store) && method != u16(Method.deflate) {
			return error('zip: unsupported compression method ${method} for "${name}"')
		}
		uncomp_sentinel := uncompressed_size == u64(u32_max)
		comp_sentinel := compressed_size == u64(u32_max)
		offset_sentinel := local_offset == u64(u32_max)
		if uncomp_sentinel || comp_sentinel || offset_sentinel {
			extra := read_zip64_extra(data[name_pos + name_len..name_pos + name_len + extra_len],
				uncomp_sentinel, comp_sentinel, offset_sentinel)!
			if uncomp_sentinel {
				uncompressed_size = extra.uncompressed_size
			}
			if comp_sentinel {
				compressed_size = extra.compressed_size
			}
			if offset_sentinel {
				local_offset = extra.local_offset
			}
		}
		if uncompressed_size > limits.max_entry_size {
			return error('zip: entry "${name}" exceeds the entry size limit (${limits.max_entry_size} bytes)')
		}
		total_uncompressed = checked_add_u64(total_uncompressed, uncompressed_size, limits.max_total_size)!
		if method == u16(Method.deflate) && compressed_size >= limits.min_ratio_input
			&& limits.max_ratio > 0 && uncompressed_size > compressed_size * limits.max_ratio {
			return error('zip: entry "${name}" exceeds the compression ratio limit (${limits.max_ratio})')
		}
		if local_offset + 30 > u64(data.len) || compressed_size > u64(data.len) - local_offset - 30 {
			return error('zip: entry "${name}" data lies outside the archive')
		}
		if map_has(by_name, name) {
			return error('zip: duplicate entry "${name}"')
		}
		by_name[name] = entries_list.len
		entries_list << Entry{
			name:              name
			method:            method_of(method)
			flags:             flags
			crc32:             crc
			compressed_size:   compressed_size
			uncompressed_size: uncompressed_size
			local_offset:      local_offset
			is_dir:            name.ends_with('/')
		}
		offset = u64(header_end)
	}
	return Archive{
		data:         data
		entries_list: entries_list
		by_name:      by_name
		limits:       limits
	}
}

// entries returns the names of all entries in central directory order.
pub fn (a Archive) entries() []string {
	mut names := []string{cap: a.entries_list.len}
	for entry in a.entries_list {
		names << entry.name
	}
	return names
}

// entry_info returns the central directory metadata for `name`.
pub fn (a Archive) entry_info(name string) !Entry {
	index := a.by_name[name] or { return error('zip: no such entry "${name}"') }
	return a.entries_list[index]
}

// extract returns the decompressed contents of `name`, verifying the local
// header, declared size and CRC-32 checksum.
pub fn (a Archive) extract(name string) ![]u8 {
	index := a.by_name[name] or { return error('zip: no such entry "${name}"') }
	entry := a.entries_list[index]
	if entry.is_dir {
		return error('zip: "${name}" is a directory')
	}
	local_pos := int(entry.local_offset)
	if local_pos + 30 > a.data.len || binary.little_endian_u32_at(a.data, local_pos) != local_header_sig {
		return error('zip: bad local header for "${name}"')
	}
	local_flags := binary.little_endian_u16_at(a.data, local_pos + 6)
	local_method := binary.little_endian_u16_at(a.data, local_pos + 8)
	local_crc := binary.little_endian_u32_at(a.data, local_pos + 14)
	local_compressed := binary.little_endian_u32_at(a.data, local_pos + 18)
	local_uncompressed := binary.little_endian_u32_at(a.data, local_pos + 22)
	name_len := int(binary.little_endian_u16_at(a.data, local_pos + 26))
	extra_len := int(binary.little_endian_u16_at(a.data, local_pos + 28))
	payload_start := checked_add_int(u64(local_pos + 30), u64(name_len + extra_len), a.data.len)!
	local_name := a.data[local_pos + 30..local_pos + 30 + name_len].bytestr()
	if validate_entry_path(local_name)! != entry.name {
		return error('zip: local and central directory names differ for "${name}"')
	}
	if local_method != u16(entry.method) || local_flags & 1 != 0 {
		return error('zip: local header mismatch for "${name}"')
	}
	// When bit 3 is set the local sizes are zero and the true sizes live in the
	// central directory.
	if local_flags & 8 == 0 && (u64(local_uncompressed) != entry.uncompressed_size
		|| u64(local_compressed) != entry.compressed_size) {
		return error('zip: local and central directory sizes differ for "${name}"')
	}
	if local_flags & 8 == 0 && local_crc != entry.crc32 {
		return error('zip: local and central directory checksums differ for "${name}"')
	}
	payload_end := checked_add_int(u64(payload_start), entry.compressed_size, a.data.len)!
	payload := a.data[payload_start..payload_end]
	mut out := []u8{}
	match entry.method {
		.store {
			if u64(payload.len) != entry.uncompressed_size {
				return error('zip: stored size mismatch for "${name}"')
			}
			out = payload.clone()
		}
		.deflate {
			limit := int(entry.uncompressed_size)
			max_safe := deflate.max_safe_inflate_output_len()
			if limit > max_safe {
				return error('zip: entry "${name}" exceeds the safe inflate limit')
			}
			res := deflate.decompress_raw_bounded(payload, limit)!
			if res.consumed != payload.len {
				return error('zip: trailing bytes in deflate stream for "${name}"')
			}
			out = res.decoded
		}
	}
	if u64(out.len) != entry.uncompressed_size {
		return error('zip: decompressed size mismatch for "${name}"')
	}
	if crc32.sum(out) != entry.crc32 {
		return error('zip: CRC-32 mismatch for "${name}"')
	}
	return out
}

// new_writer returns a Writer emitting entries with `method`.
pub fn new_writer(method Method) &Writer {
	return &Writer{
		method: method
	}
}

// write_entry adds `data` under `name` to the archive being built.
// Names are validated, duplicates are rejected, and Store is used when
// Deflate does not make the entry smaller.
pub fn (mut w Writer) write_entry(name string, data []u8) ! {
	canonical := validate_entry_path(name)!
	if w.by_name_check(canonical) {
		return error('zip: duplicate entry "${name}"')
	}
	if canonical.ends_with('/') {
		if data.len != 0 {
			return error('zip: directory entry "${name}" must be empty')
		}
	} else if u64(data.len) > w.limits.max_entry_size {
		return error('zip: entry "${name}" exceeds the entry size limit')
	}
	crc := crc32.sum(data)
	mut payload := data.clone()
	mut method := Method.store
	if w.method == .deflate && !canonical.ends_with('/') && data.len > 0 {
		mut compressed := deflate.compress_raw(data)!
		if compressed.len < payload.len {
			payload = compressed.clone()
			method = .deflate
		}
	}
	local_offset := u64(w.buf.len)
	local_header := make_local_header(canonical, method, crc, payload.len, data.len)
	w.buf << local_header
	w.buf << canonical.bytes()
	w.buf << payload
	w.entries << Entry{
		name:              canonical
		method:            method
		flags:             0x0800 // UTF-8 name
		crc32:             crc
		compressed_size:   u64(payload.len)
		uncompressed_size: u64(data.len)
		local_offset:      local_offset
		is_dir:            canonical.ends_with('/')
	}
}

// finish writes the central directory and end-of-central-directory record and
// returns the complete ZIP archive.
pub fn (mut w Writer) finish() ![]u8 {
	cd_offset := u64(w.buf.len)
	for entry in w.entries {
		header := make_central_header(entry)
		w.buf << header
		w.buf << entry.name.bytes()
	}
	cd_size := u64(w.buf.len) - cd_offset
	if cd_offset > u64(u32_max) || cd_size > u64(u32_max) || w.entries.len > int(u16_max) {
		return error('zip: archive exceeds the non-ZIP64 size limit')
	}
	mut eocd := []u8{cap: 22}
	put_u32(mut eocd, eocd_sig)
	put_u16(mut eocd, 0)
	put_u16(mut eocd, 0)
	put_u16(mut eocd, u16(w.entries.len))
	put_u16(mut eocd, u16(w.entries.len))
	put_u32(mut eocd, u32(cd_size))
	put_u32(mut eocd, u32(cd_offset))
	put_u16(mut eocd, 0)
	w.buf << eocd
	return w.buf.clone()
}

// write builds a ZIP archive containing `entries` using Deflate compression.
pub fn write(entries []WriteEntry) ![]u8 {
	return write_with_method(entries, .deflate)
}

// write_with_method builds a ZIP archive containing `entries` using `method`.
pub fn write_with_method(entries []WriteEntry, method Method) ![]u8 {
	mut w := new_writer(method)
	for entry in entries {
		w.write_entry(entry.name, entry.data)!
	}
	return w.finish()!
}

fn (w &Writer) by_name_check(name string) bool {
	for entry in w.entries {
		if entry.name == name {
			return true
		}
	}
	return false
}

fn make_local_header(name string, method Method, crc u32, payload_len int, data_len int) []u8 {
	mut out := []u8{cap: 30}
	put_u32(mut out, local_header_sig)
	put_u16(mut out, 20)
	put_u16(mut out, 0x0800)
	put_u16(mut out, u16(method))
	put_u16(mut out, 0) // mod time
	put_u16(mut out, 0) // mod date
	put_u32(mut out, crc)
	put_u32(mut out, u32(payload_len))
	put_u32(mut out, u32(data_len))
	put_u16(mut out, u16(name.len))
	put_u16(mut out, 0)
	return out
}

fn make_central_header(entry Entry) []u8 {
	mut out := []u8{cap: 46}
	put_u32(mut out, central_header_sig)
	put_u16(mut out, 20) // version made by
	put_u16(mut out, 20) // version needed
	put_u16(mut out, entry.flags)
	put_u16(mut out, u16(entry.method))
	put_u16(mut out, 0)
	put_u16(mut out, 0)
	put_u32(mut out, entry.crc32)
	put_u32(mut out, u32(entry.compressed_size))
	put_u32(mut out, u32(entry.uncompressed_size))
	put_u16(mut out, u16(entry.name.len))
	put_u16(mut out, 0) // extra
	put_u16(mut out, 0) // comment
	put_u16(mut out, 0) // disk number start
	put_u16(mut out, 0) // internal attrs
	put_u32(mut out, 0) // external attrs
	put_u32(mut out, u32(entry.local_offset))
	return out
}

fn put_u16(mut out []u8, v u16) {
	out << u8(v)
	out << u8(v >> 8)
}

fn put_u32(mut out []u8, v u32) {
	out << u8(v)
	out << u8(v >> 8)
	out << u8(v >> 16)
	out << u8(v >> 24)
}

fn checked_add_u64(a u64, b u64, limit u64) !u64 {
	if a > limit || b > limit - a {
		return error('zip: size overflow')
	}
	return a + b
}

fn checked_add_int(a u64, b u64, limit int) !int {
	if a > u64(limit) || b > u64(limit) - a {
		return error('zip: size overflow')
	}
	return int(a + b)
}

struct Zip64Extra {
mut:
	uncompressed_size u64
	compressed_size   u64
	local_offset      u64
}

fn map_has(m map[string]int, key string) bool {
	_ = m[key] or { return false }
	return true
}

fn method_of(code u16) Method {
	return if code == u16(Method.store) { .store } else { .deflate }
}

// read_zip64_extra reads the ZIP64 extended information field (id 1), whose
// 8-byte fields appear in order only for the corresponding 0xffffffff sentinel
// in the central directory header.
fn read_zip64_extra(extra []u8, want_uncompressed bool, want_compressed bool, want_offset bool) !Zip64Extra {
	mut pos := 0
	for pos + 4 <= extra.len {
		id := binary.little_endian_u16_at(extra, pos)
		len := int(binary.little_endian_u16_at(extra, pos + 2))
		pos += 4
		if pos + len > extra.len {
			return error('zip: truncated extra field')
		}
		if id == 1 {
			data := extra[pos..pos + len]
			mut need := 0
			if want_uncompressed {
				need += 8
			}
			if want_compressed {
				need += 8
			}
			if want_offset {
				need += 8
			}
			if len < need {
				return error('zip: truncated ZIP64 extra field')
			}
			mut res := Zip64Extra{}
			mut at := 0
			if want_uncompressed {
				res.uncompressed_size = binary.little_endian_u64_at(data, at)
				at += 8
			}
			if want_compressed {
				res.compressed_size = binary.little_endian_u64_at(data, at)
				at += 8
			}
			if want_offset {
				res.local_offset = binary.little_endian_u64_at(data, at)
			}
			return res
		}
		pos += len
	}
	return error('zip: missing ZIP64 extra field')
}

fn find_central_directory(data []u8) !(u64, u64, u64) {
	if data.len < 22 {
		return error('zip: too short to be a ZIP archive')
	}
	min_pos := if data.len > 22 + 65535 { data.len - 22 - 65535 } else { 0 }
	for pos := data.len - 22; pos >= min_pos; pos-- {
		if binary.little_endian_u32_at(data, pos) != eocd_sig {
			continue
		}
		comment_len := int(binary.little_endian_u16_at(data, pos + 20))
		if pos + 22 + comment_len != data.len {
			continue
		}
		mut cd_entries := u64(binary.little_endian_u16_at(data, pos + 10))
		mut cd_size := u64(binary.little_endian_u32_at(data, pos + 12))
		mut cd_offset := u64(binary.little_endian_u32_at(data, pos + 16))
		if cd_entries == u64(u16_max) || cd_size == u64(u32_max) || cd_offset == u64(u32_max) {
			if pos < 20 || binary.little_endian_u32_at(data, pos - 20) != zip64_locator_sig {
				return error('zip: ZIP64 archive is missing its locator')
			}
			zip64_offset := binary.little_endian_u64_at(data, pos - 20 + 8)
			if zip64_offset > data.len || zip64_offset + 56 > data.len {
				return error('zip: truncated ZIP64 end of central directory')
			}
			zpos := int(zip64_offset)
			if binary.little_endian_u32_at(data, zpos) != zip64_eocd_sig {
				return error('zip: bad ZIP64 end of central directory signature')
			}
			cd_entries = binary.little_endian_u64_at(data, zpos + 32)
			cd_size = binary.little_endian_u64_at(data, zpos + 40)
			cd_offset = binary.little_endian_u64_at(data, zpos + 48)
		}
		if cd_offset > data.len || cd_size > data.len - cd_offset {
			return error('zip: central directory lies outside the archive')
		}
		return cd_offset, cd_size, cd_entries
	}
	return error('zip: end of central directory not found')
}
