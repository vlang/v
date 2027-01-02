// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module tar

import io
import os

// ExtractOptions configures safe extraction. The limits bound what a hostile
// archive can do: without them a tar bomb fills the disk.
pub struct ExtractOptions {
pub mut:
	// max_total_size is the maximum number of file bytes written in total.
	max_total_size u64 = 1 << 30
	// max_entries is the maximum number of files, directories and skipped entries.
	max_entries int = 100_000
	dir_mode    int = 0o755
	file_mode   int = 0o644
}

// Extractor implements Reader and writes directories and regular files from a
// tar stream below `dest`. It is a safe extractor, not a faithful one:
//
//   - entry paths that are absolute, contain `..`, or would go through an
//     existing symbolic link are rejected;
//   - on Windows, drive letters, alternate data stream names (`file:stream`)
//     and reserved device names (`CON`, `NUL`, `COM1`...) are rejected;
//   - existing files are never overwritten, and links, devices and FIFOs are skipped;
//   - the size and entry-count limits in ExtractOptions are enforced.
//
// The tar header mode is not exposed by the streaming reader, so files and
// directories get the modes from ExtractOptions. The link check is best effort:
// like every path-based check it has a race with a concurrent attacker, so
// extract into a directory only the extracting process can write to.
//
// Reader callbacks cannot return errors; the first failure is kept in `err`,
// stops the stream, and is returned by finish.
pub struct Extractor {
	dest    string
	options ExtractOptions = ExtractOptions{}
mut:
	file          os.File
	current       string
	current_size  u64
	written       u64
	total_written u64
	entries       int
pub mut:
	// extracted lists the files written, in archive order.
	extracted []string
	// skipped lists the kinds of the non-regular entries (links, devices, FIFOs) that were
	// not created.
	skipped []string
	// err is the first error, empty when extraction succeeded.
	err string
}

// new_extractor returns an Extractor that writes below `dest`.
pub fn new_extractor(dest string, options ExtractOptions) &Extractor {
	return &Extractor{
		dest:    dest
		options: options
	}
}

// extract_tar_file extracts `tar_path` below `dest` and returns the written
// files. See Extractor for the safety rules.
pub fn extract_tar_file(tar_path string, dest string, options ExtractOptions) ![]string {
	mut e := new_extractor(dest, options)
	read_tar_file(tar_path, e) or {
		e.fail(err.msg())
	}
	e.finish()!
	return e.extracted
}

// extraction_decompress_limit derives a bound on decompressed tar bytes from
// the extractor's own limits: file contents plus tar headers and padding.
fn extraction_decompress_limit(options ExtractOptions) int {
	max := u64(max_int)
	entry_budget := if u64(options.max_entries) > max / 1024 {
		max
	} else {
		u64(options.max_entries) * 1024
	}
	content_budget := options.max_total_size
	if content_budget >= max - 4096 || entry_budget > max - 4096 - content_budget {
		return max_int
	}
	return int(content_budget + entry_budget + 4096)
}

// extract_tar_gz_file extracts `tar_gz_path` below `dest` and returns the
// written files. See Extractor for the safety rules.
pub fn extract_tar_gz_file(tar_gz_path string, dest string, options ExtractOptions) ![]string {
	mut e := new_extractor(dest, options)
	read_tar_gz_file_streaming_bounded(tar_gz_path, e, extraction_decompress_limit(options)) or {
		e.fail(err.msg())
	}
	e.finish()!
	return e.extracted
}

// extract_tar_bytes extracts the tar archive in `data` below `dest` and
// returns the written files. See Extractor for the safety rules.
pub fn extract_tar_bytes(data []u8, dest string, options ExtractOptions) ![]string {
	mut e := new_extractor(dest, options)
	read_tar_bytes(data, e) or {
		e.fail(err.msg())
	}
	e.finish()!
	return e.extracted
}

// extract_tar_gz_bytes extracts the tar.gz archive in `data` below `dest` and
// returns the written files. See Extractor for the safety rules.
pub fn extract_tar_gz_bytes(data []u8, dest string, options ExtractOptions) ![]string {
	mut e := new_extractor(dest, options)
	read_tar_gz_bytes_streaming_bounded(data, e, extraction_decompress_limit(options)) or {
		e.fail(err.msg())
	}
	e.finish()!
	return e.extracted
}

// extract_tar_reader extracts a tar archive streamed through `r` below `dest`
// and returns the written files, without holding the archive in memory. See
// Extractor for the safety rules.
pub fn extract_tar_reader(r io.Reader, dest string, options ExtractOptions) ![]string {
	mut e := new_extractor(dest, options)
	read_tar_reader(r, e) or {
		e.fail(err.msg())
	}
	e.finish()!
	return e.extracted
}

// finish closes the last file and returns the first recorded error, if any.
pub fn (mut e Extractor) finish() ! {
	e.finish_file()
	if e.err != '' {
		return error(e.err)
	}
}

fn (mut e Extractor) fail(message string) {
	if e.err == '' {
		// An empty `err` means success, so an error without a message needs one.
		e.err = if message == '' { 'tar: cannot read the archive' } else { message }
	}
}

fn (mut e Extractor) finish_file() {
	if e.file.is_opened {
		e.file.close()
		if e.written != e.current_size {
			e.fail('tar: incomplete file "${e.current}"')
		}
		if e.err == '' {
			e.extracted << e.current
		} else {
			os.rm(e.current) or {}
		}
		e.current = ''
	}
}

// safe_path validates an archive entry path and returns it joined below dest.
fn (mut e Extractor) safe_path(entry string, directory bool) string {
	if entry == '' {
		return e.path_error(entry, 'is empty')
	}
	if entry.contains('\x00') {
		return e.path_error(entry, 'contains a NUL byte')
	}
	normalized := entry.replace('\\', '/')
	if normalized.starts_with('/') {
		return e.path_error(entry, 'is absolute')
	}
	mut parts := []string{}
	for part in normalized.split('/') {
		if part == '' || part == '.' {
			continue
		}
		if part == '..' {
			return e.path_error(entry, 'escapes the destination')
		}
		$if windows {
			if part.contains(':') {
				return e.path_error(entry, 'contains a drive letter or alternate data stream')
			}
			if part.ends_with(' ') || part.ends_with('.') {
				return e.path_error(entry, 'has a trailing space or dot')
			}
			stem := part.split('.')[0].trim_right(' ').to_upper()
			if stem in ['CON', 'PRN', 'AUX', 'NUL', 'COM1', 'COM2', 'COM3', 'COM4', 'COM5', 'COM6',
				'COM7', 'COM8', 'COM9', 'LPT1', 'LPT2', 'LPT3', 'LPT4', 'LPT5', 'LPT6', 'LPT7',
				'LPT8', 'LPT9'] {
				return e.path_error(entry, 'names a reserved Windows device')
			}
		}
		parts << part
	}
	if parts.len == 0 && !directory {
		return e.path_error(entry, 'is empty')
	}
	if e.dest == '' || os.is_link(e.dest) {
		return e.path_error(entry, 'requires a nonempty destination without a symbolic link')
	}
	mut full := e.dest
	for part in parts {
		full = os.join_path(full, part)
		// Refuse to write through a symbolic link that already exists in dest.
		if os.is_link(full) {
			return e.path_error(entry, 'goes through a symbolic link')
		}
	}
	return full
}

fn (mut e Extractor) path_error(entry string, reason string) string {
	e.fail('tar: refusing entry "${entry}": ${reason}')
	return ''
}

fn (mut e Extractor) dir_block(mut read Read, _size u64) {
	if e.err != '' {
		read.stop_early = true
		return
	}
	e.finish_file()
	if e.entries >= e.options.max_entries {
		e.fail('tar: too many entries (limit ${e.options.max_entries})')
		read.stop_early = true
		return
	}
	path := e.safe_path(read.get_path(), true)
	if path == '' {
		read.stop_early = true
		return
	}
	os.mkdir_all(path, mode: e.options.dir_mode) or {
		e.fail('tar: cannot create directory ${path}: ${err}')
		read.stop_early = true
		return
	}
	e.entries++
}

fn (mut e Extractor) file_block(mut read Read, size u64) {
	if e.err != '' {
		read.stop_early = true
		return
	}
	e.finish_file()
	if e.entries >= e.options.max_entries {
		e.fail('tar: too many entries (limit ${e.options.max_entries})')
		read.stop_early = true
		return
	}
	if size > e.options.max_total_size - e.total_written {
		e.fail('tar: archive exceeds the size limit (${e.options.max_total_size} bytes)')
		read.stop_early = true
		return
	}
	path := e.safe_path(read.get_path(), false)
	if path == '' {
		read.stop_early = true
		return
	}
	os.mkdir_all(os.dir(path), mode: e.options.dir_mode) or {
		e.fail('tar: cannot create the parent of ${path}: ${err}')
		read.stop_early = true
		return
	}
	file := os.open_file(path, 'wxb', e.options.file_mode) or {
		e.fail('tar: cannot create ${path}: ${err}')
		read.stop_early = true
		return
	}
	e.file = file
	e.current = path
	e.current_size = size
	e.written = 0
	e.entries++
}

fn (mut e Extractor) data_block(mut read Read, data []u8, _pending int) {
	if e.err != '' {
		read.stop_early = true
		return
	}
	if read.get_special() == .global {
		return
	}
	if !e.file.is_opened || e.current == '' {
		e.fail('tar: file data without a file entry')
		read.stop_early = true
		return
	}
	if e.written + u64(data.len) > e.current_size {
		e.fail('tar: entry "${e.current}" is larger than its declared size')
		read.stop_early = true
		return
	}
	written := e.file.write(data) or {
		e.fail('tar: cannot write ${e.current}: ${err}')
		read.stop_early = true
		return
	}
	if written != data.len {
		e.fail('tar: short write to ${e.current}')
		read.stop_early = true
		return
	}
	e.written += u64(data.len)
	e.total_written += u64(data.len)
}

fn (mut e Extractor) other_block(mut read Read, details string) {
	if e.err != '' {
		read.stop_early = true
		return
	}
	special := read.get_special()
	if special in [.ignore, .unknown] {
		e.finish_file()
		if e.entries >= e.options.max_entries {
			e.fail('tar: too many entries (limit ${e.options.max_entries})')
			read.stop_early = true
			return
		}
		e.entries++
		e.skipped << details
	}
}
