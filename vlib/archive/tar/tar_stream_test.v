// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module tar

import bytes
import io
import os

// ChunkedReader returns at most `max` bytes per read, like a network stream.
struct ChunkedReader {
	data []u8
	max  int
mut:
	pos int
}

fn (mut c ChunkedReader) read(mut buf []u8) !int {
	if c.pos >= c.data.len {
		return io.Eof{}
	}
	want := if buf.len < c.max { buf.len } else { c.max }
	n := if want < c.data.len - c.pos { want } else { c.data.len - c.pos }
	for i in 0 .. n {
		buf[i] = c.data[c.pos + i]
	}
	c.pos += n
	return n
}

struct StreamCollector {
mut:
	dirs            []string
	files           map[string][]u8
	last            string
	stop_after_file bool
}

fn (mut c StreamCollector) dir_block(mut read Read, _size u64) {
	c.dirs << read.get_path()
}

fn (mut c StreamCollector) file_block(mut read Read, _size u64) {
	c.last = read.get_path()
	c.files[c.last] = []u8{}
	if c.stop_after_file {
		read.stop_early = true
	}
}

fn (mut c StreamCollector) data_block(mut read Read, data []u8, _pending int) {
	path := read.get_path()
	if path == c.last {
		c.files[path] << data
	}
}

fn (mut c StreamCollector) other_block(mut _read Read, _details string) {
}

fn stream_tar_bytes() ![]u8 {
	mut buf := bytes.new_buffer()
	mut w := new_writer(&buf, WriterOptions{})
	w.add_dir('top')!
	w.add_file('top/a.txt', 'hello streaming'.bytes())!
	mut big := []u8{len: 1500}
	for i in 0 .. big.len {
		big[i] = u8(i % 251)
	}
	w.add_file('top/big.bin', big)!
	w.add_file('top/empty.txt', []u8{})!
	w.close()!
	return buf.bytes()
}

fn test_read_tar_reader_streams_blocks() {
	data := stream_tar_bytes()!
	mut source := &ChunkedReader{
		data: data
		max:  7
	}
	mut collector := &StreamCollector{}
	read_tar_reader(source, collector)!
	assert collector.dirs == ['top/']
	assert collector.files['top/a.txt']!.bytestr() == 'hello streaming'
	assert collector.files['top/big.bin']!.len == 1500
	assert collector.files['top/empty.txt']! == []u8{}
	assert source.pos == data.len
}

fn test_read_tar_reader_stops_early() {
	data := stream_tar_bytes()!
	mut source := &ChunkedReader{
		data: data
		max:  64
	}
	mut collector := &StreamCollector{
		stop_after_file: true
	}
	read_tar_reader(source, collector)!
	assert collector.files.len == 1
	assert source.pos < data.len, 'the rest of the stream should be unread'
}

fn test_read_tar_reader_accepts_an_empty_stream() {
	mut source := &ChunkedReader{
		data: []u8{}
		max:  64
	}
	mut collector := &StreamCollector{}
	read_tar_reader(source, collector)!
	assert collector.files.len == 0
}

fn test_read_tar_reader_rejects_truncated_and_garbage_input() {
	data := stream_tar_bytes()!
	mut truncated := &ChunkedReader{
		data: data[..600].clone()
		max:  64
	}
	if _ := read_tar_reader(truncated, &StreamCollector{}) {
		assert false, 'truncated archive was streamed'
	}
	// A corrupt header byte fails its checksum, as with the whole-buffer reader.
	mut corrupted := data.clone()
	corrupted[10] ^= 0xff
	mut garbage := &ChunkedReader{
		data: corrupted
		max:  64
	}
	if _ := read_tar_reader(garbage, &StreamCollector{}) {
		assert false, 'corrupt header was streamed as a tar archive'
	}
}

fn test_extract_tar_reader() {
	dir := os.join_path(os.vtmp_dir(), 'tar_stream_extract_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	data := stream_tar_bytes()!
	mut source := &ChunkedReader{
		data: data
		max:  13
	}
	out := os.join_path(dir, 'out')
	files := extract_tar_reader(source, out, ExtractOptions{})!
	assert files.len == 3
	assert os.read_file(os.join_path(out, 'top/a.txt'))! == 'hello streaming'
	assert os.read_file(os.join_path(out, 'top/empty.txt'))! == ''
}

// SilentErrorReader fails with an error that has no message.
struct SilentErrorReader {}

fn (mut r SilentErrorReader) read(mut _buf []u8) !int {
	return error('')
}

// read_tar_from_os_file streams `data` through an os.File, which ends with os.Eof.
fn read_tar_from_os_file(path string, data []u8, mut collector StreamCollector) ! {
	os.write_file_array(path, data)!
	mut file := os.open(path)!
	defer {
		file.close()
	}
	read_tar_reader(file, collector)!
}

fn extract_tar_from_os_file(path string, data []u8, dest string) ![]string {
	os.write_file_array(path, data)!
	mut file := os.open(path)!
	defer {
		file.close()
	}
	return extract_tar_reader(file, dest, ExtractOptions{})!
}

fn test_read_tar_reader_from_os_file() {
	dir := os.join_path(os.vtmp_dir(), 'tar_stream_os_file_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'a.tar')
	data := stream_tar_bytes()!
	// The complete archive, and the archive without its two end blocks.
	for size in [data.len, data.len - 1024] {
		mut collector := &StreamCollector{}
		read_tar_from_os_file(path, data[..size], mut collector)!
		assert collector.dirs == ['top/']
		assert collector.files.len == 3
		assert collector.files['top/a.txt']!.bytestr() == 'hello streaming'
		assert collector.files['top/big.bin']!.len == 1500
	}
	mut empty := &StreamCollector{}
	read_tar_from_os_file(path, []u8{}, mut empty)!
	assert empty.dirs.len == 0
	assert empty.files.len == 0
	for size in [100, 1124] {
		mut message := ''
		mut collector := &StreamCollector{}
		read_tar_from_os_file(path, data[..size], mut collector) or { message = err.msg() }
		assert message == 'tar: truncated block in the stream', 'archive cut at ${size} bytes'
	}
}

fn test_extract_tar_reader_reports_read_errors() {
	dir := os.join_path(os.vtmp_dir(), 'tar_stream_errors_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'a.tar')
	data := stream_tar_bytes()!
	files := extract_tar_from_os_file(path, data, os.join_path(dir, 'full'))!
	assert files.len == 3
	// Both cuts are inside a header, so no file is left incomplete.
	for size in [100, 1124] {
		mut message := ''
		extract_tar_from_os_file(path, data[..size], os.join_path(dir, 'cut_${size}')) or {
			message = err.msg()
		}
		assert message == 'tar: truncated block in the stream', 'archive cut at ${size} bytes'
	}
	mut message := ''
	extract_tar_reader(&SilentErrorReader{}, os.join_path(dir, 'silent'), ExtractOptions{}) or {
		message = err.msg()
	}
	assert message == 'tar: cannot read the archive'
}
