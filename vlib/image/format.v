// Copyright (c) 2026 The V Authors. All rights reserved.
// Portions derived from Go's image package.
// Copyright 2010 The Go Authors. All rights reserved.
// Use of the original Go source is governed by Go's BSD-style license.
@[has_globals]
module image

import io
import os

// err_format indicates that decoding encountered an unknown format.
pub const err_format = 'image: unknown format'

// DecodeFn decodes an image from a registered format.
pub type DecodeFn = fn (mut PeekReader) !Image

// DecodeConfigFn decodes an image configuration from a registered format.
pub type DecodeConfigFn = fn (mut PeekReader) !Config

struct Format {
	name          string
	magic         string
	decode        DecodeFn       @[required]
	decode_config DecodeConfigFn @[required]
}

__global (
	registered_formats []Format
)

// PeekReader is an io.Reader that can also peek ahead without consuming bytes.
pub interface PeekReader {
mut:
	read(mut buf []u8) !int
	peek(n int) ![]u8
}

struct BufferedPeekReader {
mut:
	reader        io.Reader
	buf           []u8
	offset        int
	pending_error ?IError
}

// register_format registers an image format for use by decode and decode_config.
pub fn register_format(name string, magic string, decode DecodeFn, decode_config DecodeConfigFn) {
	registered_formats << Format{
		name:          name
		magic:         magic
		decode:        decode
		decode_config: decode_config
	}
}

fn as_reader(reader io.Reader) PeekReader {
	return BufferedPeekReader{
		reader: reader
	}
}

// read implements io.Reader for BufferedPeekReader.
pub fn (mut r BufferedPeekReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	mut copied := 0
	if r.offset < r.buf.len {
		copied = copy(mut buf, r.buf[r.offset..])
		r.offset += copied
		if copied == buf.len {
			return copied
		}
	}
	if pending := r.pending_error {
		if copied > 0 {
			return copied
		}
		r.pending_error = none
		return pending
	}
	read := r.reader.read(mut buf[copied..]) or {
		if copied > 0 {
			r.pending_error = err
			return copied
		}
		return err
	}
	if read < 0 || read > buf.len - copied {
		return error('image: invalid reader byte count')
	}
	return copied + read
}

// peek returns the next n bytes without consuming them.
pub fn (mut r BufferedPeekReader) peek(n int) ![]u8 {
	if n < 0 {
		return error('image: negative peek length')
	}
	for r.buf.len - r.offset < n {
		if pending := r.pending_error {
			return pending
		}
		missing := n - (r.buf.len - r.offset)
		mut tmp := []u8{len: missing}
		read := r.reader.read(mut tmp) or {
			r.pending_error = err
			return err
		}
		if read < 0 || read > tmp.len {
			return error('image: invalid reader byte count')
		}
		if read <= 0 {
			return io.Eof{}
		}
		r.buf << tmp[..read]
	}
	return r.buf[r.offset..r.offset + n]
}

fn match_magic(magic string, b []u8) bool {
	if magic.len != b.len {
		return false
	}
	for i, c in b {
		if magic[i] != c && magic[i] != `?` {
			return false
		}
	}
	return true
}

// sniff determines the registered format of r's data.
fn sniff(mut r PeekReader) !Format {
	for f in registered_formats {
		b := r.peek(f.magic.len) or {
			if err is io.Eof || err is os.Eof {
				continue
			}
			return err
		}
		if match_magic(f.magic, b) {
			return f
		}
	}
	return error(err_format)
}

// SliceReader reads an in-memory byte slice as an io.Reader for decode_bytes.
struct SliceReader {
	data []u8
mut:
	pos int
}

// read implements io.Reader for SliceReader.
fn (mut r SliceReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	n := copy(mut buf, r.data[r.pos..])
	r.pos += n
	return n
}

// decode_bytes decodes an image from an encoded byte slice in a registered
// format. It is the in-memory counterpart of decode, for data that is already
// held in memory; the format packages must be imported to register a format,
// as with decode.
pub fn decode_bytes(data []u8) !(Image, string) {
	return decode(SliceReader{
		data: data
	})
}

// decode_config_bytes decodes the color model and dimensions of an encoded
// byte slice in a registered format. It is the in-memory counterpart of
// decode_config.
pub fn decode_config_bytes(data []u8) !(Config, string) {
	return decode_config(SliceReader{
		data: data
	})
}

// max_config_prefix is how much of an image decode_config_random reads: it
// covers the header of every registered format.
const max_config_prefix = 1 << 20

// decode_config_random reads the color model and dimensions of an image from a
// random-access source of `size` bytes, without reading the whole image: at
// most 1 MiB is read, enough for the header of every registered format. The
// source is not closed, and a source that cannot serve those bytes fails as
// with decode_config.
pub fn decode_config_random(r io.RandomReader, size u64) !(Config, string) {
	want := if size < u64(max_config_prefix) { int(size) } else { max_config_prefix }
	mut data := []u8{len: want}
	mut done := 0
	for done < want {
		mut chunk := unsafe { data[done..] }
		n := r.read_from(u64(done), mut chunk)!
		if n <= 0 {
			break
		}
		done += n
	}
	return decode_config_bytes(data[..done])
}

// decode decodes an image from a registered format.
pub fn decode(reader io.Reader) !(Image, string) {
	mut r := as_reader(reader)
	f := sniff(mut r)!
	m := f.decode(mut r)!
	return m, f.name
}

// decode_config decodes the color model and dimensions of a registered format.
pub fn decode_config(reader io.Reader) !(Config, string) {
	mut r := as_reader(reader)
	f := sniff(mut r)!
	c := f.decode_config(mut r)!
	return c, f.name
}
