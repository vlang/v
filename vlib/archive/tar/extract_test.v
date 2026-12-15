// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module tar

import compress.gzip
import os

fn ex_octal(mut b []u8, pos int, digits int, v u64) {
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

fn ex_checksum(mut b []u8) {
	mut v := u64(0)
	for n in 0 .. 512 {
		if n < 148 || n > 155 {
			v += b[n]
		} else {
			v += 0x20
		}
	}
	ex_octal(mut b, 148, 8, v)
}

fn ex_header(name string, typeflag u8, size u64) []u8 {
	mut b := []u8{len: 512}
	for i, c in name {
		b[i] = c
	}
	ex_octal(mut b, 100, 8, 0o644)
	ex_octal(mut b, 124, 12, size)
	b[156] = typeflag
	b[257] = `u`
	b[258] = `s`
	b[259] = `t`
	b[260] = `a`
	b[261] = `r`
	b[263] = `0`
	b[264] = `0`
	ex_checksum(mut b)
	return b
}

fn ex_data(content string) []u8 {
	blocks := (content.len + 511) / 512
	mut b := []u8{len: blocks * 512}
	for i, c in content {
		b[i] = c
	}
	return b
}

fn ex_archive(blocks [][]u8) []u8 {
	mut all := []u8{}
	for b in blocks {
		all << b
	}
	all << []u8{len: 1024} // two blank blocks end the archive
	return all
}

fn ex_write(dir string, data []u8) !string {
	os.mkdir_all(dir)!
	path := os.join_path(dir, 'test.tar')
	os.write_file_array(path, data)!
	return path
}

fn test_extracts_directories_and_files() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_ok_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	archive := ex_archive([ex_header('top/', `5`, 0), ex_header('top/a.txt', `0`, 5), ex_data('hello'),
		ex_header('top/sub/b.txt', `0`, 3), ex_data('bye')])
	path := ex_write(dir, archive)!
	out := os.join_path(dir, 'out')
	files := extract_tar_file(path, out, ExtractOptions{})!
	assert files.len == 2
	assert files[0].ends_with('a.txt')
	assert files[1].ends_with('b.txt')
	assert os.read_file(os.join_path(out, 'top/a.txt'))! == 'hello'
	assert os.read_file(os.join_path(out, 'top/sub/b.txt'))! == 'bye'
	assert os.is_dir(os.join_path(out, 'top'))
}

fn test_extracts_tar_gz() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_gz_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	os.mkdir_all(dir)!
	archive := ex_archive([ex_header('gz.txt', `0`, 2), ex_data('ok')])
	path := os.join_path(dir, 'test.tar.gz')
	os.write_file_array(path, gzip.compress(archive)!)!
	out := os.join_path(dir, 'out')
	files := extract_tar_gz_file(path, out, ExtractOptions{})!
	assert files.len == 1
	assert os.read_file(os.join_path(out, 'gz.txt'))! == 'ok'
}

fn test_rejects_path_traversal() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_traversal_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	for entry in ['../escape.txt', 'a/../../escape.txt', '/abs_escape.txt'] {
		archive := ex_archive([ex_header(entry, `0`, 3), ex_data('bad')])
		path := ex_write(dir, archive)!
		out := os.join_path(dir, 'out')
		if _ := extract_tar_file(path, out, ExtractOptions{}) {
			assert false, '${entry} was extracted'
		}
	}
	assert !os.exists(os.join_path(dir, 'escape.txt'))
	assert !os.exists(os.join_path(dir, 'abs_escape.txt'))
}

fn test_skips_links() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_links_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	archive := ex_archive([ex_header('link', `2`, 0), ex_header('hard', `1`, 0)])
	path := ex_write(dir, archive)!
	out := os.join_path(dir, 'out')
	mut e := new_extractor(out, ExtractOptions{})
	read_tar_file(path, e)!
	e.finish()!
	assert e.skipped == ['sym_link', 'hard_link']
	assert !os.exists(os.join_path(out, 'link'))
	assert !os.exists(os.join_path(out, 'hard'))
}

fn test_rejects_writing_through_a_symlink() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_symlink_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	outside := os.join_path(dir, 'outside')
	out := os.join_path(dir, 'out')
	os.mkdir_all(outside)!
	os.mkdir_all(out)!
	os.symlink(outside, os.join_path(out, 'sub')) or { return } // needs a privilege on Windows
	archive := ex_archive([ex_header('sub/evil.txt', `0`, 3), ex_data('bad')])
	path := ex_write(dir, archive)!
	if _ := extract_tar_file(path, out, ExtractOptions{}) {
		assert false, 'extracted through a symlink'
	} else {
		assert err.msg().contains('symbolic link')
	}
	assert !os.exists(os.join_path(outside, 'evil.txt'))
}

fn test_enforces_size_limit() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_size_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	archive := ex_archive([ex_header('big.txt', `0`, 100)])
	path := ex_write(dir, archive)!
	out := os.join_path(dir, 'out')
	if _ := extract_tar_file(path, out, ExtractOptions{
		max_total_size: 10
	}) {
		assert false, 'size limit was not enforced'
	} else {
		assert err.msg().contains('size limit')
	}
}

fn test_enforces_entry_limit() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_entries_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	archive := ex_archive([ex_header('one.txt', `0`, 1), ex_data('1'), ex_header('two.txt',
		`0`, 1), ex_data('2')])
	path := ex_write(dir, archive)!
	out := os.join_path(dir, 'out')
	if _ := extract_tar_file(path, out, ExtractOptions{
		max_entries: 1
	}) {
		assert false, 'entry limit was not enforced'
	} else {
		assert err.msg().contains('too many entries')
	}
}

fn test_rejects_windows_specific_names() {
	$if windows {
		dir := os.join_path(os.vtmp_dir(), 'tar_extract_names_${os.getpid()}')
		defer {
			os.rmdir_all(dir) or {}
		}
		archive := ex_archive([ex_header('CON', `0`, 1), ex_data('x'), ex_header('f.txt:ads',
			`0`, 1), ex_data('x')])
		path := ex_write(dir, archive)!
		out := os.join_path(dir, 'out')
		if _ := extract_tar_file(path, out, ExtractOptions{}) {
			assert false, 'reserved names were extracted'
		} else {
			assert err.msg().contains('reserved Windows device')
		}
	}
}

fn test_extract_uses_file_mode_and_preserves_existing_files() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_mode_${os.getpid()}')
	defer { os.rmdir_all(dir) or {} }
	out := os.join_path(dir, 'out')
	path := ex_write(dir, ex_archive([ex_header('./', `5`, 0), ex_header('./item', `0`, 1),
		ex_data('a')]))!
	files := extract_tar_file(path, out, ExtractOptions{ file_mode: 0o600 })!
	assert files == [os.join_path(out, 'item')]
	$if !windows {
		info := os.stat(files[0])!
		assert info.mode & 0o777 == 0o600
	}
	os.write_file(files[0], 'keep')!
	if _ := extract_tar_file(path, out, ExtractOptions{}) {
		assert false, 'overwrote an existing file'
	}
	assert os.read_file(files[0])! == 'keep'
}

fn test_extract_incomplete_file_is_not_reported_or_left_open() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_short_${os.getpid()}')
	defer { os.rmdir_all(dir) or {} }
	path := ex_write(dir, ex_header('short', `0`, 8))!
	out := os.join_path(dir, 'out')
	mut e := new_extractor(out, ExtractOptions{})
	read_tar_file(path, e)!
	if _ := e.finish() {
		assert false, 'accepted an incomplete file'
	} else {
		assert err.msg().contains('incomplete file')
	}
	assert e.extracted.len == 0
	assert !os.exists(os.join_path(out, 'short'))
}

fn test_extract_limits_skipped_entries() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_skipped_${os.getpid()}')
	defer { os.rmdir_all(dir) or {} }
	path := ex_write(dir, ex_archive([ex_header('a', `2`, 0), ex_header('b', `2`, 0)]))!
	if _ := extract_tar_file(path, os.join_path(dir, 'out'), ExtractOptions{ max_entries: 1 }) {
		assert false, 'ignored skipped entries when enforcing the limit'
	} else {
		assert err.msg().contains('too many entries')
	}
}
