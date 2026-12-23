// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module tar

import io

// WriterOptions configures a Writer. The modes and mtime are written into
// every header; mtime 0 is the deterministic default.
pub struct WriterOptions {
pub mut:
	file_mode int = 0o644
	dir_mode  int = 0o755
	mtime     i64
}

// Writer writes a tar archive to an io.Writer. Entries are added whole with
// add_file and add_dir, and close writes the two terminating blank blocks.
// The underlying writer is not closed; the caller owns it. After an error the
// stream may be incomplete and must be abandoned.
@[heap]
pub struct Writer {
mut:
	w       io.Writer
	options WriterOptions
	closed  bool
}

// new_writer returns a Writer that writes archives to w.
pub fn new_writer(w io.Writer, options WriterOptions) &Writer {
	return &Writer{
		w:       w
		options: options
	}
}

// add_file adds a regular file entry holding `data`. The name is split into
// the ustar prefix and name fields when it does not fit the name field; a
// name that cannot be split that way is rejected before anything is written, and
// so is a name ending in `/`, which other tar readers treat as a directory.
pub fn (mut tw Writer) add_file(name string, data []u8) ! {
	if tw.closed {
		return error('tar: writer is closed')
	}
	if name.ends_with('/') {
		return error('tar: file entry name ends with a slash: ${name}')
	}
	name_field, prefix_field := tar_split_name(name)!
	header := tw.build_header(name_field, prefix_field, tw.options.file_mode, u64(data.len),
		u8(BlockHeader.file))!
	tw.write_all(header)!
	tw.write_all(data)!
	pad := (512 - data.len % 512) % 512
	if pad > 0 {
		tw.write_all([]u8{len: pad})!
	}
}

// add_dir adds a directory entry. A trailing slash is appended when missing.
// An empty name is rejected before anything is written.
pub fn (mut tw Writer) add_dir(name string) ! {
	if tw.closed {
		return error('tar: writer is closed')
	}
	if name == '' {
		return error('tar: entry name is empty')
	}
	dir_name := if name.ends_with('/') { name } else { '${name}/' }
	name_field, prefix_field := tar_split_name(dir_name)!
	header := tw.build_header(name_field, prefix_field, tw.options.dir_mode, 0,
		u8(BlockHeader.dir))!
	tw.write_all(header)!
}

// close writes the two terminating blank blocks. It does not close the
// underlying writer, and calling it again is a no-op.
pub fn (mut tw Writer) close() ! {
	if tw.closed {
		return
	}
	tw.write_all([]u8{len: 1024})!
	tw.closed = true
}

fn (mut tw Writer) write_all(data []u8) ! {
	mut written := 0
	for written < data.len {
		n := tw.w.write(data[written..])!
		if n <= 0 || n > data.len - written {
			return error('tar: writer made no progress')
		}
		written += n
	}
}

// tar_split_name splits `name` into ustar name and prefix fields. The reader
// accepts at most 100 bytes of name and 131 bytes of prefix, so a split must
// satisfy both; anything longer is rejected.
fn tar_split_name(name string) !([]u8, []u8) {
	if name == '' {
		return error('tar: entry name is empty')
	}
	name_bytes := name.bytes()
	for b in name_bytes {
		if b == 0 {
			return error('tar: entry name contains a NUL byte')
		}
	}
	if name_bytes.len <= 100 {
		return name_bytes, []u8{}
	}
	for i := name_bytes.len - 1; i >= 0; i-- {
		if name_bytes[i] != `/` {
			continue
		}
		prefix_len := i
		suffix_len := name_bytes.len - i - 1
		if prefix_len >= 1 && prefix_len <= 131 && suffix_len >= 1 && suffix_len <= 100 {
			return name_bytes[i + 1..].clone(), name_bytes[..i].clone()
		}
	}
	return error('tar: entry name does not fit the ustar name and prefix fields: ${name}')
}

fn (tw Writer) build_header(name_field []u8, prefix_field []u8, mode int, size u64, typeflag u8) ![]u8 {
	if mode < 0 {
		return error('tar: invalid entry mode ${mode}')
	}
	if tw.options.mtime < 0 {
		return error('tar: invalid modification time ${tw.options.mtime}')
	}
	mut block := []u8{len: 512}
	for i, b in name_field {
		block[i] = b
	}
	tar_put_octal(mut block, 100, 8, u64(mode))!
	tar_put_octal(mut block, 124, 12, size)!
	tar_put_octal(mut block, 136, 12, u64(tw.options.mtime))!
	block[156] = typeflag
	for i, c in 'ustar' {
		block[257 + i] = c
	}
	block[263] = `0`
	block[264] = `0`
	for i, b in prefix_field {
		block[345 + i] = b
	}
	mut sum := u64(0)
	for n := 0; n < 512; n++ {
		if n < 148 || n > 155 {
			sum += block[n]
		} else {
			sum += 0x20
		}
	}
	tar_put_octal(mut block, 148, 8, sum)!
	return block
}

// tar_put_octal writes `value` as zero-padded octal in a field of `width`
// bytes ending with a NUL terminator, rejecting values that do not fit.
fn tar_put_octal(mut block []u8, pos int, width int, value u64) ! {
	mut digits := 1
	mut n := value
	for n >= 8 {
		n /= 8
		digits++
	}
	if digits > width - 1 {
		return error('tar: value ${value} does not fit in a ${width}-byte octal field')
	}
	for i in pos .. pos + width {
		block[i] = `0`
	}
	block[pos + width - 1] = 0
	mut v := value
	for i := pos + width - 2; i >= pos; i-- {
		block[i] = u8(`0` + (v % 8))
		v /= 8
	}
}
