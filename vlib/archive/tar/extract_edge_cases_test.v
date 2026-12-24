// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module tar

import compress.gzip
import os

// Helpers to build synthetic tar archives in memory, so each edge case below
// is pinned by exact bytes instead of by a binary fixture.

fn tx_octal(mut b []u8, pos int, digits int, v u64) {
	mut n := v
	mut i := digits - 2
	for {
		b[pos + i] = u8(`0` + (n % 8))
		n /= 8
		if n == 0 || i == 0 {
			break
		}
		i--
	}
}

fn tx_checksum(mut b []u8) {
	mut v := u64(0)
	for n in 0 .. 512 {
		if n < 148 || n > 155 {
			v += b[n]
		} else {
			v += 0x20
		}
	}
	tx_octal(mut b, 148, 8, v)
}

fn tx_header(name string, typeflag u8, size u64) []u8 {
	mut b := []u8{len: 512}
	for i, c in name {
		b[i] = c
	}
	tx_octal(mut b, 100, 8, 0o644)
	tx_octal(mut b, 124, 12, size)
	b[156] = typeflag
	b[257] = `u`
	b[258] = `s`
	b[259] = `t`
	b[260] = `a`
	b[261] = `r`
	b[263] = `0`
	b[264] = `0`
	tx_checksum(mut b)
	return b
}

fn tx_data(content string) []u8 {
	blocks := (content.len + 511) / 512
	mut b := []u8{len: blocks * 512}
	for i, c in content {
		b[i] = c
	}
	return b
}

fn tx_archive(blocks [][]u8) []u8 {
	mut all := []u8{}
	for b in blocks {
		all << b
	}
	all << []u8{len: 1024} // two blank blocks end the archive
	return all
}

fn tx_write(dir string, data []u8) !string {
	os.mkdir_all(dir)!
	path := os.join_path(dir, 'test.tar')
	os.write_file_array(path, data)!
	return path
}

fn tx_tmp(name string) string {
	return os.join_path(os.vtmp_dir(), 'tar_${name}_${os.getpid()}')
}

fn test_extract_reports_a_corrupt_tar() {
	dir := tx_tmp('extract_corrupt')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut bad := tx_header('bad.txt', `0`, 1)
	bad[0] = `B` // breaks the stored checksum
	path := tx_write(dir, tx_archive([bad, tx_data('x')]))!
	if _ := extract_tar_file(path, os.join_path(dir, 'out'), ExtractOptions{}) {
		assert false, 'accepted a corrupt archive'
	} else {
		assert err.msg().contains('Checksum error'), 'msg "${err.msg()}"'
	}
}

fn test_extract_reports_a_non_gzip_stream() {
	dir := tx_tmp('extract_corrupt_gz')
	defer {
		os.rmdir_all(dir) or {}
	}
	os.mkdir_all(dir)!
	path := os.join_path(dir, 'test.tar.gz')
	os.write_file_array(path, tx_archive([tx_header('x.txt', `0`, 1), tx_data('x')]))!
	if _ := extract_tar_gz_file(path, os.join_path(dir, 'out'), ExtractOptions{}) {
		assert false, 'accepted a non gzip stream'
	} else {
		assert err.msg().contains('bad magic'), 'msg "${err.msg()}"'
	}
}

fn test_extract_ignores_pax_global_header_data() {
	dir := tx_tmp('extract_pax')
	defer {
		os.rmdir_all(dir) or {}
	}
	archive := tx_archive([
		tx_header('pax_global_header', `g`, 5),
		tx_data('path='),
		tx_header('real.txt', `0`, 2),
		tx_data('hi'),
	])
	path := tx_write(dir, archive)!
	out := os.join_path(dir, 'out')
	files := extract_tar_file(path, out, ExtractOptions{})!
	assert files == [os.join_path(out, 'real.txt')], 'files ${files}'
	assert os.read_file(files[0])! == 'hi'
}

fn test_extract_limits_directory_entries() {
	dir := tx_tmp('extract_dir_limit')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := tx_write(dir, tx_archive([tx_header('one/', `5`, 0), tx_header('two/', `5`, 0)]))!
	if _ := extract_tar_file(path, os.join_path(dir, 'out'), ExtractOptions{
		max_entries: 1
	}) {
		assert false, 'directory entries were not counted'
	} else {
		assert err.msg().contains('too many entries'), 'msg "${err.msg()}"'
	}
}

fn test_extract_rejects_an_empty_entry_name() {
	dir := tx_tmp('extract_empty_name')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := tx_write(dir, tx_archive([tx_header('', `0`, 0)]))!
	if _ := extract_tar_file(path, os.join_path(dir, 'out'), ExtractOptions{}) {
		assert false, 'accepted an empty entry name'
	} else {
		assert err.msg().contains('is empty'), 'msg "${err.msg()}"'
	}
}

fn test_extract_rejects_a_dot_only_entry() {
	dir := tx_tmp('extract_dot')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := tx_write(dir, tx_archive([tx_header('.', `0`, 0)]))!
	if _ := extract_tar_file(path, os.join_path(dir, 'out'), ExtractOptions{}) {
		assert false, 'accepted a dot only entry'
	} else {
		assert err.msg().contains('is empty'), 'msg "${err.msg()}"'
	}
}

fn test_extract_rejects_a_directory_that_escapes() {
	dir := tx_tmp('extract_dir_escape')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := tx_write(dir, tx_archive([tx_header('../', `5`, 0)]))!
	if _ := extract_tar_file(path, os.join_path(dir, 'out'), ExtractOptions{}) {
		assert false, 'accepted an escaping directory'
	} else {
		assert err.msg().contains('escapes the destination'), 'msg "${err.msg()}"'
	}
}

fn test_extract_reports_a_directory_conflict() {
	dir := tx_tmp('extract_dir_conflict')
	defer {
		os.rmdir_all(dir) or {}
	}
	out := os.join_path(dir, 'out')
	os.mkdir_all(out)!
	os.write_file(os.join_path(out, 'blocked'), 'x')!
	path := tx_write(dir, tx_archive([tx_header('blocked/', `5`, 0)]))!
	if _ := extract_tar_file(path, out, ExtractOptions{}) {
		assert false, 'created a directory over a file'
	} else {
		assert err.msg().contains('cannot create directory'), 'msg "${err.msg()}"'
	}
}

fn test_extract_reports_a_parent_conflict() {
	dir := tx_tmp('extract_parent_conflict')
	defer {
		os.rmdir_all(dir) or {}
	}
	out := os.join_path(dir, 'out')
	os.mkdir_all(out)!
	os.write_file(os.join_path(out, 'blocked'), 'x')!
	path := tx_write(dir, tx_archive([tx_header('blocked/child.txt', `0`, 1), tx_data('x')]))!
	if _ := extract_tar_file(path, out, ExtractOptions{}) {
		assert false, 'created a file below a file'
	} else {
		assert err.msg().contains('cannot create the parent'), 'msg "${err.msg()}"'
	}
}

fn test_extract_rejects_an_empty_destination() {
	dir := tx_tmp('extract_empty_dest')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := tx_write(dir, tx_archive([tx_header('a.txt', `0`, 1), tx_data('a')]))!
	if _ := extract_tar_file(path, '', ExtractOptions{}) {
		assert false, 'extracted into an empty destination'
	} else {
		assert err.msg().contains('nonempty destination'), 'msg "${err.msg()}"'
	}
}

fn test_extract_rejects_windows_streams_and_trailing_dots() {
	$if windows {
		dir := tx_tmp('extract_win_names')
		defer {
			os.rmdir_all(dir) or {}
		}
		out := os.join_path(dir, 'out')
		for name in ['file.txt:stream', 'trailing.', 'trailing '] {
			path := tx_write(dir, tx_archive([tx_header(name, `0`, 1), tx_data('x')]))!
			if _ := extract_tar_file(path, out, ExtractOptions{}) {
				assert false, '${name} was extracted'
			}
		}
	}
}

fn test_extract_empty_archive_writes_nothing() {
	dir := tx_tmp('extract_empty')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := tx_write(dir, tx_archive([]))!
	files := extract_tar_file(path, os.join_path(dir, 'out'), ExtractOptions{})!
	assert files == [], 'files ${files}'
}

struct TxReader {
mut:
	files []string
	data  []u8
	stop  bool
}

fn (mut r TxReader) dir_block(mut _read Read, _size u64) {}

fn (mut r TxReader) file_block(mut read Read, _size u64) {
	r.files << read.get_path()
	if r.stop {
		read.stop_early = true
	}
}

fn (mut r TxReader) data_block(mut _read Read, data []u8, _pending int) {
	r.data << data
}

fn (mut r TxReader) other_block(mut _read Read, _details string) {}

fn test_read_chunks_stops_when_the_reader_stops() {
	archive := tx_archive([tx_header('a.txt', `0`, 1), tx_data('a'), tx_header('b.txt', `0`, 1),
		tx_data('b')])
	gz := gzip.compress(archive)!
	mut reader := &TxReader{
		stop: true
	}
	mut d := new_decompressor(new_untar(reader))
	result := d.read_chunks(gz)!
	assert result == .stop_early, 'result ${result}'
	assert reader.files == ['a.txt'], 'files ${reader.files}'
}

fn test_read_chunks_spans_multiple_chunks() {
	content := 'a'.repeat(40 * 1024)
	archive := tx_archive([tx_header('big.txt', `0`, u64(content.len)), tx_data(content)])
	gz := gzip.compress(archive)!
	mut reader := &TxReader{}
	mut d := new_decompressor(new_untar(reader))
	result := d.read_chunks(gz)!
	assert result == .end_archive, 'result ${result}'
	assert reader.files == ['big.txt'], 'files ${reader.files}'
	assert reader.data.len == content.len, 'data len ${reader.data.len}'
}

fn test_long_name_applies_only_to_the_immediately_following_header() {
	long_name := 'a/very/long/path/that/exceeds/one/hundred/characters/file.txt'
	// The GNU `L` entry names the zero-size header that immediately follows.
	// read_data() never runs for that header, so the next short-name entry must
	// not inherit the long path.
	archive := tx_archive([
		tx_header('././@LongLink', `L`, u64(long_name.len)),
		tx_data(long_name),
		tx_header('zero_size.txt', `0`, 0),
		tx_header('second.txt', `0`, 3),
		tx_data('abc'),
	])
	mut reader := &TxReader{}
	read_tar_bytes(archive, reader)!
	assert reader.files == [long_name, 'second.txt'], 'files ${reader.files}'
	assert reader.data.bytestr() == 'abc'
}

fn test_extract_path_reads_a_nul_terminated_name() {
	mut u := new_untar(&TxReader{})
	for i, c in 'dir/file.txt' {
		u.buffer[i] = c
	}
	assert u.extract_path() == 'dir/file.txt'
	for i := 0; i < 512; i++ {
		u.buffer[i] = `a`
	}
	assert u.extract_path() == 'a'.repeat(512)
}
