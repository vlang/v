// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

// archive provides one API over zip and tar (including .tar.gz) archives,
// with content-based format detection and safe extraction. 7z signatures are
// recognized by `detect_format`, but 7z decompression is not implemented.
module archive

import archive.tar
import archive.zip
import compress.deflate
import compress.gzip
import os

// Format is the archive container detected from the leading bytes of a file.
pub enum Format {
	unknown
	zip
	tar
	gzip_tar
	seven_zip
}

// Options bounds the work performed on untrusted archives. `max_ratio` is the
// maximum allowed ratio of total uncompressed bytes to compressed input bytes
// and only applies once the input is at least `min_ratio_input` bytes.
pub struct Options {
pub mut:
	max_entry_size  u64 = 256 * 1024 * 1024
	max_total_size  u64 = 1 << 30
	max_ratio       u64 = 200
	min_ratio_input u64 = 4096
	max_entries     int = 100_000
	max_name_len    int = 4096
}

// Info describes one member of an opened archive.
pub struct Info {
pub:
	name   string
	size   u64
	is_dir bool
}

// Archive is a parsed zip or tar archive with a common read-only interface.
pub struct Archive {
pub:
	format  Format
	options Options
mut:
	zip_archive zip.Archive
	files       map[string][]u8
	dirs        map[string]bool
	names       []string
}

// detect_format identifies an archive container from `data`'s magic bytes.
// It returns `.unknown` when no supported signature matches.
pub fn detect_format(data []u8) Format {
	if data.len >= 4 {
		// ZIP local file header or empty end of central directory.
		if data[0] == `P` && data[1] == `K`
			&& ((data[2] == 3 && data[3] == 4) || (data[2] == 5 && data[3] == 6)) {
			return .zip
		}
		// 7z signature: 37 7a bc af 27 1c.
		if data[0] == 0x37 && data[1] == 0x7a && data[2] == 0xbc && data[3] == 0xaf
			&& data.len >= 6 && data[4] == 0x27 && data[5] == 0x1c {
			return .seven_zip
		}
	}
	if data.len >= 2 && data[0] == 0x1f && data[1] == 0x8b {
		return .gzip_tar
	}
	if is_tar(data) {
		return .tar
	}
	return .unknown
}

fn is_tar(data []u8) bool {
	if data.len >= 265 {
		magic := data[257..262].bytestr()
		if magic == 'ustar' || magic == 'ustar ' {
			return true
		}
	}
	if data.len < 512 {
		return false
	}
	// Old-style tar archives have no ustar magic; verify the header checksum.
	mut stored := u64(0)
	for i := 148; i < 156; i++ {
		if data[i] < `0` || data[i] > `7` {
			return false
		}
		stored = stored * 8 + u64(data[i] - `0`)
	}
	mut sum := u64(0)
	for i := 0; i < 512; i++ {
		sum += if i >= 148 && i < 156 { u64(` `) } else { u64(data[i]) }
	}
	return sum == stored
}

// open parses `data` as an archive with default safety limits.
pub fn open(data []u8) !Archive {
	return open_with_options(data, Options{})
}

// open_with_options parses `data` using `options`, validating all member
// names, declared sizes and total expansion ratio before returning.
pub fn open_with_options(data []u8, options Options) !Archive {
	if options.max_entry_size == 0 || options.max_total_size == 0 || options.max_entries <= 0 {
		return error('archive: limits must be positive')
	}
	format := detect_format(data)
	match format {
		.zip {
			zip_archive := zip.reader_with_limits(data, zip.Limits{
				max_entry_size:  options.max_entry_size
				max_total_size:  options.max_total_size
				max_ratio:       options.max_ratio
				min_ratio_input: options.min_ratio_input
				max_entries:     options.max_entries
				max_name_len:    options.max_name_len
			})!
			mut total := u64(0)
			names := zip_archive.entries()
			for name in names {
				total += zip_archive.entry_info(name)!.uncompressed_size
			}
			check_total_ratio(data.len, total, options)!
			return Archive{
				format:      .zip
				options:     options
				zip_archive: zip_archive
				names:       names
			}
		}
		.tar, .gzip_tar {
			tar_data := if format == .gzip_tar {
				mut limit := options.max_total_size + u64(options.max_entries) * 512 + 1024
				safe := u64(deflate.max_safe_inflate_output_len())
				if limit > safe {
					limit = safe
				}
				if limit > u64(max_int) {
					limit = u64(max_int)
				}
				gzip.decompress_bounded(data, int(limit))!
			} else {
				data
			}
			mut collector := &TarCollector{
				options: options
			}
			if tar_data.len % 512 == 0 {
				tar.read_tar_bytes(tar_data, collector) or { collector.fail(err.msg()) }
			} else {
				mut padded := []u8{cap: tar_data.len + 512 - tar_data.len % 512}
				padded << tar_data
				for padded.len % 512 != 0 {
					padded << u8(0)
				}
				tar.read_tar_bytes(padded, collector) or { collector.fail(err.msg()) }
			}
			collector.finish()!
			check_total_ratio(data.len, collector.total_uncompressed, options)!
			return Archive{
				format:  format
				options: options
				files:   collector.files
				dirs:    collector.dirs
				names:   collector.names
			}
		}
		.seven_zip {
			return error('archive: 7z format is detected but decompression is not supported')
		}
		.unknown {
			return error('archive: unrecognized archive format')
		}
	}
}

fn check_total_ratio(input_len int, total_uncompressed u64, options Options) ! {
	if options.max_ratio == 0 || u64(input_len) < options.min_ratio_input {
		return
	}
	exceeds := if options.max_ratio > max_u64 / u64(input_len) {
		total_uncompressed / options.max_ratio > u64(input_len)
	} else {
		total_uncompressed > u64(input_len) * options.max_ratio
	}
	if exceeds {
		return error('archive: total compression ratio exceeds ${options.max_ratio}')
	}
}

// list returns the member names in archive order.
pub fn (a Archive) list() []string {
	return a.names
}

// find returns the member names containing `substring`, in archive order.
pub fn (a Archive) find(substring string) []string {
	mut matches := []string{}
	for name in a.names {
		if name.contains(substring) {
			matches << name
		}
	}
	return matches
}

// info returns metadata for `name`.
pub fn (a Archive) info(name string) !Info {
	canonical := zip.validate_entry_path(name)!
	if a.format == .zip {
		entry := a.zip_archive.entry_info(canonical)!
		return Info{
			name:   entry.name
			size:   entry.uncompressed_size
			is_dir: entry.is_dir
		}
	}
	if a.dirs[canonical] {
		return Info{
			name:   canonical
			size:   0
			is_dir: true
		}
	}
	data := a.files[canonical] or { return error('archive: no such entry "${name}"') }
	return Info{
		name:   canonical
		size:   u64(data.len)
		is_dir: false
	}
}

// extract returns the contents of the regular file `name`. Path traversal names
// are rejected even when they are not present in the archive.
pub fn (a Archive) extract(name string) ![]u8 {
	canonical := zip.validate_entry_path(name)!
	if a.format == .zip {
		return a.zip_archive.extract(canonical)!
	}
	if a.dirs[canonical] {
		return error('archive: "${name}" is a directory')
	}
	data := a.files[canonical] or { return error('archive: no such entry "${name}"') }
	return data.clone()
}

// extract_all writes every member below `dir`, refusing absolute paths, `..`
// components, symlinks, Windows reserved device names, and writes that would
// exceed the configured size limits. Existing files are never overwritten.
pub fn (a Archive) extract_all(dir string) ! {
	if dir == '' || os.is_link(dir) {
		return error('archive: destination must be a nonempty path that is not a symbolic link')
	}
	os.mkdir_all(dir)!
	if os.is_link(dir) {
		return error('archive: destination is a symbolic link')
	}
	root := os.abs_path(dir).trim_right(os.path_separator)
	mut written := u64(0)
	for name in a.names {
		info := a.info(name)!
		target := confined_path(root, name)!
		if info.is_dir {
			os.mkdir_all(target, mode: 0o755)!
			continue
		}
		data := a.extract(name)!
		if u64(data.len) > a.options.max_entry_size {
			return error('archive: entry "${name}" exceeds the entry size limit')
		}
		if written + u64(data.len) > a.options.max_total_size {
			return error('archive: archive exceeds the total size limit')
		}
		os.mkdir_all(os.dir(target), mode: 0o755)!
		write_exclusive(target, data)!
		written += u64(data.len)
	}
}

// confined_path validates the member name and joins it below `root`, checking
// every intermediate component for existing symbolic links.
fn confined_path(root string, name string) !string {
	canonical := zip.validate_entry_path(name)!
	mut full := root
	for part in canonical.split('/') {
		if part == '' {
			continue
		}
		full = os.join_path(full, part)
		if os.is_link(full) {
			return error('archive: entry "${name}" goes through a symbolic link')
		}
		mut abs := os.abs_path(full)
		mut prefix := root
		$if windows {
			abs = abs.replace('/', '\\')
			prefix = prefix.replace('/', '\\')
		}
		if !abs.starts_with(prefix + os.path_separator) {
			return error('archive: entry "${name}" escapes the destination')
		}
	}
	return full
}

fn write_exclusive(path string, data []u8) ! {
	mut f := os.open_file(path, 'wxb', 0o644)!
	n := f.write(data) or {
		f.close()
		return err
	}
	f.close()
	if n != data.len {
		return error('archive: short write to ${path}')
	}
}

// TarCollector implements tar.Reader, gathering regular files and directories
// into memory under the configured size and entry limits.
struct TarCollector {
	options Options
mut:
	stop_early         bool
	err                string
	current_name       string
	current_size       u64
	current_written    u64
	total_uncompressed u64
	entries            int
	files              map[string][]u8
	dirs               map[string]bool
	names              []string
}

fn (mut c TarCollector) fail(message string) {
	if c.err == '' {
		c.err = message
	}
	c.stop_early = true
}

fn (mut c TarCollector) finish() ! {
	if c.err != '' {
		return error(c.err)
	}
}

fn (mut c TarCollector) canonical(name string) string {
	clean := zip.validate_entry_path(name) or {
		c.fail('archive: ${err}')
		return ''
	}
	if clean.len > c.options.max_name_len {
		c.fail('archive: entry name "${name}" is too long')
		return ''
	}
	return clean
}

fn (mut c TarCollector) dir_block(mut read tar.Read, _size u64) {
	if c.err != '' {
		read.stop_early = true
		return
	}
	path := c.canonical(read.get_path())
	if path == '' {
		read.stop_early = true
		return
	}
	if !c.dirs[path] && !map_has(c.files, path) {
		if c.entries >= c.options.max_entries {
			c.fail('archive: too many entries (limit ${c.options.max_entries})')
			read.stop_early = true
			return
		}
		c.entries++
		c.names << path
	}
	c.dirs[path] = true
}

fn (mut c TarCollector) file_block(mut read tar.Read, size u64) {
	if c.err != '' {
		read.stop_early = true
		return
	}
	path := c.canonical(read.get_path())
	if path == '' {
		read.stop_early = true
		return
	}
	if c.entries >= c.options.max_entries {
		c.fail('archive: too many entries (limit ${c.options.max_entries})')
		read.stop_early = true
		return
	}
	if size > c.options.max_entry_size {
		c.fail('archive: entry "${path}" exceeds the entry size limit')
		read.stop_early = true
		return
	}
	if size > c.options.max_total_size - c.total_uncompressed {
		c.fail('archive: archive exceeds the total size limit')
		read.stop_early = true
		return
	}
	if map_has(c.files, path) || c.dirs[path] {
		c.fail('archive: duplicate entry "${path}"')
		read.stop_early = true
		return
	}
	c.entries++
	c.names << path
	c.files[path] = []u8{}
	c.current_name = path
	c.current_size = size
	c.current_written = 0
}

fn (mut c TarCollector) data_block(mut read tar.Read, data []u8, _pending int) {
	if c.err != '' {
		read.stop_early = true
		return
	}
	if read.get_special() == .global {
		return
	}
	if c.current_name == '' {
		c.fail('archive: file data without a file entry')
		read.stop_early = true
		return
	}
	if c.current_written + u64(data.len) > c.current_size {
		c.fail('archive: entry "${c.current_name}" is larger than its declared size')
		read.stop_early = true
		return
	}
	c.files[c.current_name] << data
	c.current_written += u64(data.len)
	c.total_uncompressed += u64(data.len)
	if c.current_written == c.current_size {
		c.current_name = ''
	}
}

fn (mut c TarCollector) other_block(mut read tar.Read, _details string) {
	if c.err != '' {
		read.stop_early = true
		return
	}
	special := read.get_special()
	if special in [.blank_1, .blank_2, .global, .long_name] {
		return
	}
	if c.entries >= c.options.max_entries {
		c.fail('archive: too many entries (limit ${c.options.max_entries})')
		read.stop_early = true
		return
	}
	c.entries++
}

fn map_has(m map[string][]u8, key string) bool {
	_ = m[key] or { return false }
	return true
}
