// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module tar

import bytes
import compress.gzip
import os

struct WriterCollector {
mut:
	dirs  []string
	files map[string][]u8
	last  string
}

fn (mut c WriterCollector) dir_block(mut read Read, _size u64) {
	c.dirs << read.get_path()
}

fn (mut c WriterCollector) file_block(mut read Read, _size u64) {
	c.last = read.get_path()
	c.files[c.last] = []u8{}
}

fn (mut c WriterCollector) data_block(mut read Read, data []u8, _pending int) {
	path := read.get_path()
	if path == c.last {
		c.files[path] << data
	}
}

fn (mut c WriterCollector) other_block(mut _read Read, _details string) {
}

fn collect_tar(data []u8) !&WriterCollector {
	mut collector := &WriterCollector{}
	mut untar := new_untar(collector)
	untar.read_all_blocks(data)!
	return collector
}

struct ShortWriter {
mut:
	buf []u8
}

fn (mut w ShortWriter) write(p []u8) !int {
	n := if p.len > 7 { 7 } else { p.len }
	w.buf << p[..n]
	return n
}

fn test_writer_round_trip() {
	mut buf := bytes.new_buffer()
	mut w := new_writer(&buf, WriterOptions{})
	w.add_dir('top')!
	w.add_file('top/empty.txt', []u8{})!
	w.add_file('top/a.txt', 'hello'.bytes())!
	w.add_file('top/bin.dat', [u8(0), 0xff, 1, 2])!
	w.close()!
	data := buf.bytes()
	assert data.len % 512 == 0
	assert data[data.len - 1024..].all(|b| b == 0)

	collected := collect_tar(data)!
	assert collected.dirs == ['top/']
	assert collected.files['top/empty.txt'] == []u8{}
	assert collected.files['top/a.txt']!.bytestr() == 'hello'
	assert collected.files['top/bin.dat']! == [u8(0), 0xff, 1, 2]
}

fn test_writer_sizes_at_block_boundaries() {
	mut buf := bytes.new_buffer()
	mut w := new_writer(&buf, WriterOptions{})
	mut expected := map[string][]u8{}
	for size in [1, 511, 512, 513, 1024] {
		mut content := []u8{len: size}
		for i in 0 .. size {
			content[i] = u8(i % 251)
		}
		name := 'f${size}.bin'
		w.add_file(name, content)!
		expected[name] = content
	}
	w.close()!
	collected := collect_tar(buf.bytes())!
	for name, content in expected {
		assert collected.files[name]! == content, 'size mismatch for ${name}'
	}
}

fn test_writer_long_and_invalid_names() {
	mut buf := bytes.new_buffer()
	mut w := new_writer(&buf, WriterOptions{})
	long_name := 'a'.repeat(50) + '/' + 'b'.repeat(60)
	w.add_file(long_name, 'x'.bytes())!
	w.close()!
	collected := collect_tar(buf.bytes())!
	assert collected.files[long_name]!.bytestr() == 'x'

	mut buf2 := bytes.new_buffer()
	mut w2 := new_writer(&buf2, WriterOptions{})
	mut rejected := false
	w2.add_file('x'.repeat(101), 'x'.bytes()) or { rejected = true }
	assert rejected, 'unsplittable long name was accepted'
	assert buf2.bytes().len == 0
	rejected = false
	w2.add_file('', 'x'.bytes()) or { rejected = true }
	assert rejected, 'empty name was accepted'
	rejected = false
	w2.add_file('a\x00b', 'x'.bytes()) or { rejected = true }
	assert rejected, 'name containing NUL was accepted'
	assert buf2.bytes().len == 0
}

fn test_writer_rejects_empty_directory_name() {
	mut buf := bytes.new_buffer()
	mut w := new_writer(&buf, WriterOptions{})
	mut message := ''
	w.add_dir('') or { message = err.msg() }
	assert message == 'tar: entry name is empty'
	assert buf.bytes().len == 0
}

fn test_writer_rejects_file_names_ending_in_a_slash() {
	mut buf := bytes.new_buffer()
	mut w := new_writer(&buf, WriterOptions{})
	for name in ['b/', 'a/b/', '/'] {
		mut message := ''
		w.add_file(name, 'two'.bytes()) or { message = err.msg() }
		assert message == 'tar: file entry name ends with a slash: ${name}'
		assert buf.bytes().len == 0
	}
}

fn test_writer_close_lifecycle() {
	mut buf := bytes.new_buffer()
	mut w := new_writer(&buf, WriterOptions{})
	w.close()!
	assert buf.bytes().len == 1024
	w.close()!
	assert buf.bytes().len == 1024
	mut rejected := false
	w.add_file('a.txt', 'x'.bytes()) or { rejected = true }
	assert rejected, 'add after close was accepted'
	collected := collect_tar(buf.bytes())!
	assert collected.files.len == 0
}

fn test_writer_extract_round_trip() {
	dir := os.join_path(os.vtmp_dir(), 'tar_writer_extract_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut buf := bytes.new_buffer()
	mut w := new_writer(&buf, WriterOptions{})
	w.add_dir('sub')!
	w.add_file('sub/a.txt', 'extracted'.bytes())!
	w.close()!

	out := os.join_path(dir, 'out')
	mut extractor := new_extractor(out, ExtractOptions{})
	mut untar := new_untar(extractor)
	untar.read_all_blocks(buf.bytes())!
	extractor.finish()!
	assert extractor.extracted.len == 1
	assert os.read_file(os.join_path(out, 'sub/a.txt'))! == 'extracted'
}

fn test_writer_short_writes_and_gzip_composition() {
	mut short := &ShortWriter{}
	mut w := new_writer(short, WriterOptions{})
	w.add_file('a.txt', 'hello hello hello'.bytes())!
	w.close()!
	collected := collect_tar(short.buf)!
	assert collected.files['a.txt']!.bytestr() == 'hello hello hello'

	mut buf := bytes.new_buffer()
	mut w2 := new_writer(&buf, WriterOptions{})
	w2.add_file('gz.txt', 'gzipped'.bytes())!
	w2.close()!
	collector2 := &WriterCollector{}
	mut decompressor := new_decompressor(new_untar(collector2))
	decompressor.read_all(gzip.compress(buf.bytes())!)!
	assert collector2.files['gz.txt']!.bytestr() == 'gzipped'
}
