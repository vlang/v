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
	return ex_header_mode(name, typeflag, size, 0o644)
}

fn ex_header_mode(name string, typeflag u8, size u64, mode u64) []u8 {
	mut b := []u8{len: 512}
	for i, c in name {
		b[i] = c
	}
	ex_octal(mut b, 100, 8, mode)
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

fn test_read_and_extract_tar_bytes_without_a_file() {
	dir := os.join_path(os.vtmp_dir(), 'tar_bytes_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	archive := ex_archive([ex_header('dir/', `5`, 0), ex_header('dir/a.txt', `0`, 5), ex_data('hello')])
	mut reader := &TestReader{}
	read_tar_bytes(archive, reader)!
	assert reader.texts['dir/a.txt'] == 'hello'
	out := os.join_path(dir, 'out')
	files := extract_tar_bytes(archive, out, ExtractOptions{})!
	assert files.len == 1
	assert os.read_file(os.join_path(out, 'dir/a.txt'))! == 'hello'
}

fn test_read_and_extract_tar_gz_bytes_without_a_file() {
	dir := os.join_path(os.vtmp_dir(), 'tar_gz_bytes_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	archive := ex_archive([ex_header('gz.txt', `0`, 2), ex_data('ok')])
	gz := gzip.compress(archive)!
	mut reader := &TestReader{}
	read_tar_gz_bytes(gz, reader)!
	assert reader.texts['gz.txt'] == 'ok'
	out := os.join_path(dir, 'out')
	files := extract_tar_gz_bytes(gz, out, ExtractOptions{})!
	assert files.len == 1
	assert os.read_file(os.join_path(out, 'gz.txt'))! == 'ok'
}

fn test_tar_bytes_rejects_invalid_data() {
	mut rejected := 0
	read_tar_bytes([u8(1), 2, 3], &TestReader{}) or { rejected += 1 }
	read_tar_gz_bytes([u8(1), 2, 3], &TestReader{}) or { rejected += 1 }
	archive := ex_archive([ex_header('a.txt', `0`, 5), ex_data('hello')])
	truncated := archive[..600].clone()
	read_tar_bytes(truncated, &TestReader{}) or { rejected += 1 }
	assert rejected == 3
	// Empty plain bytes are an end of file, not an error, matching the file API.
	mut empty_reader := &TestReader{}
	read_tar_bytes([]u8{}, empty_reader)!
	assert empty_reader.files.len == 0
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
	path := ex_write(dir, ex_archive([ex_header('./', `5`, 0), ex_header_mode('./item', `0`,
		1, 0), ex_data('a')]))!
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

fn test_extract_applies_header_mode() {
	dir := os.join_path(os.vtmp_dir(), 'tar_extract_header_mode_${os.getpid()}')
	defer { os.rmdir_all(dir) or {} }
	archive := ex_archive([ex_header_mode('secure/', `5`, 0, 0o700), ex_header_mode('secure/run.sh',
		`0`, 1, 0o755), ex_data('x'), ex_header_mode('suid', `0`, 1, 0o4755), ex_data('y'),
		ex_header_mode('plain.txt', `0`, 1, 0), ex_data('z')])
	path := ex_write(dir, archive)!
	out := os.join_path(dir, 'out')
	files := extract_tar_file(path, out, ExtractOptions{
		file_mode: 0o600
	})!
	assert files.len == 3, 'files ${files}'
	$if !windows {
		// The umask may clear bits: compare with entries created with every
		// permission requested, under the same umask.
		ref_file := os.join_path(dir, 'ref_file')
		mut rf := os.open_file(ref_file, 'w', 0o777)!
		rf.close()
		ref_mask := os.inode(ref_file).bitmask()
		ref_dir := os.join_path(dir, 'ref_dir')
		os.mkdir(ref_dir, mode: 0o777)!
		ref_dir_mask := os.inode(ref_dir).bitmask()

		dir_mode := os.inode(os.join_path(out, 'secure')).bitmask()
		assert dir_mode == u32(0o700) & ref_dir_mask, 'directory mode ${dir_mode:o}'
		run_mode := os.inode(os.join_path(out, 'secure/run.sh')).bitmask()
		assert run_mode == u32(0o755) & ref_mask, 'executable mode ${run_mode:o}'
		suid := os.stat(os.join_path(out, 'suid'))!
		assert suid.mode & 0o777 == u32(0o755) & ref_mask, 'suid file mode ${suid.mode & 0o777:o}'
		assert suid.mode & 0o7000 == 0, 'special bits applied ${suid.mode & 0o7000:o}'
		plain_mode := os.inode(os.join_path(out, 'plain.txt')).bitmask()
		assert plain_mode == u32(0o600) & ref_mask, 'fallback mode ${plain_mode:o}'
	}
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

const testdata = os.join_path(@DIR, 'testdata')

// files copied from golang: https://github.com/golang/go/blob/master/src/archive/tar/testdata/file-and-dir.tar	
fn test_golang_testdata() {
	// [ ] dir       | 0 bytes | folder
	// [ ] small.txt | 5 bytes | file
	kilts := 'Kilts'.bytes()
	r1 := new_test_reader('file-and-dir.tar', false)!
	assert r1.dirs[0] == 'dir/'
	assert r1.files['small.txt'] == 5
	assert r1.data['small.txt'] == kilts
	assert r1.other[0] == 'block:4 special:blank_1 continue'
	assert r1.other[1] == 'block:5 special:blank_2 end_archive'

	// [ ] small.txt  |  5 bytes | file
	// [ ] small2.txt | 11 bytes | file
	r2 := new_test_reader('gnu.tar', false)!
	assert r2.dirs.len == 0
	assert r2.files['small.txt'] == 5
	assert r2.files['small2.txt'] == 11
	assert r2.data['small.txt'] == kilts
	assert r2.data['small2.txt'] == 'Google.com\n'.bytes()

	// [ ] h1<?><?><?><?>bye | 0 bytes
	r3 := new_test_reader('gnu-not-utf8.tar', false)!
	r3_filename := [u8(`h`), `i`, 0x80, 0x81, 0x82, 0x83, `b`, `y`, `e`].bytestr()
	r3_file_len := r3.files[r3_filename] or { assert false, 'file not found: ${r3_filename}' }
	assert r3_file_len == 0
	assert r3.other.len == 2

	// [ ] 0123456789 | 0 bytes
	r4 := new_test_reader('gnu-long-nul.tar', false)!
	assert r4.dirs.len == 0
	r4_filename := '0123456789'
	r4_file_len := r4.files[r4_filename] or {
		assert false, 'file ${r4_filename} not found in ${r4.files.keys()}'
	}
	assert r4_file_len == 0
	assert r4.other[0] == 'block:1 special:long_name size:161'
	assert r4.other[1] == 'block:2 special:long_name data_part:161'

	// [ ] ☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹ | 0 bytes
	r5 := new_test_reader('gnu-utf8.tar', false)!
	r5_filename := '☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹☺☻☹'
	r5_file_len := r5.files[r5_filename] or { assert false, 'file not found: ${r5_filename}' }
	assert r5_file_len == 0
	assert r5.other[0] == 'block:1 special:long_name size:163'
	assert r5.other[1] == 'block:2 special:long_name data_part:163'
}

fn test_long_long_short() {
	// test long path (human) substitute another long path (chimp) then a normal path (cat)
	r1 := new_test_reader_gz('life.tar.gz', false)!

	mammal := 'life/Animalia/Chordata/Mammalia'
	human := '${mammal}/Primates_Haplorhini_Simiiformes/Hominidae_Homininae_Hominini/Homo/Homo sapiens.txt'
	chimp := '${mammal}/Primates_Haplorhini_Simiiformes/Hominidae_Homininae_Hominini/Pan/Pan troglodytes.txt'
	cat := '${mammal}/Carnivora_Feliformia/Felidae_Felinae/Felis/Felis catus.txt'
	assert human.len > 100
	assert chimp.len > 100
	assert cat.len <= 100
	assert r1.files[human] == 35
	assert r1.files[chimp] == 40
	assert r1.files[cat] == 33
	assert r1.texts[human] == 'https://en.wikipedia.org/wiki/Human'
	assert r1.texts[chimp] == 'https://en.wikipedia.org/wiki/Chimpanzee'
	assert r1.texts[cat] == 'https://en.wikipedia.org/wiki/Cat'
}

@[heap]
struct ChunksCollector {
mut:
	blocks [][]u8 = [][]u8{cap: 2}
}

fn (mut collector ChunksCollector) collect(block []u8) !ReadResult {
	collector.blocks << block.clone()
	return .continue
}

fn test_chunks_reader_keeps_pending_bytes_between_chunks() {
	mut collector := &ChunksCollector{}
	mut block1 := []u8{len: 512}
	mut block2 := []u8{len: 512}
	for i in 0 .. 512 {
		block1[i] = u8((i * 3) % 251)
		block2[i] = u8((i * 7) % 251)
	}

	mut data := []u8{cap: block1.len + block2.len}
	data << block1
	data << block2

	mut chunks := ChunksReader{
		read_block_fn: collector.collect
	}

	assert chunks.read_blocks(data[..700]) == .continue
	assert collector.blocks.len == 1
	assert collector.blocks[0] == block1
	assert chunks.pending == 188

	assert chunks.read_blocks(data[700..900]) == .continue
	assert collector.blocks.len == 1
	assert chunks.pending == 388

	assert chunks.read_blocks(data[900..]) == .continue
	assert collector.blocks.len == 2
	assert collector.blocks[1] == block2
	assert chunks.pending == 0
}

struct TestReader {
	debug bool
mut:
	dirs  []string
	files map[string]u64
	data  map[string][]u8
	texts map[string]string
	other []string

	last_file string
	last_data []u8
}

// new_test_reader reads files *.tar
fn new_test_reader(tar_file string, debug bool) !&TestReader {
	mut reader := &TestReader{
		debug: debug
	}
	read_tar_file('${testdata}/${tar_file}', reader)!
	return reader
}

// new_test_reader_gz reads files *.tar.gz
fn new_test_reader_gz(tar_gz_file string, debug bool) !&TestReader {
	mut reader := &TestReader{
		debug: debug
	}
	read_tar_gz_file('${testdata}/${tar_gz_file}', reader)!
	return reader
}

fn (mut t TestReader) dir_block(mut read Read, size u64) {
	t.dirs << read.get_path()
	if t.debug {
		println('DIR   #${read.get_block_number()} ${read.get_path()}')
	}
}

fn (mut t TestReader) file_block(mut read Read, size u64) {
	t.last_file = read.get_path()
	t.files[t.last_file] = size
	if t.debug {
		println('FILE  #${read.get_block_number()} ${read.get_path()}')
	}
}

fn (mut t TestReader) data_block(mut read Read, data []u8, pending int) {
	path := read.get_path()
	if t.debug {
		println('DATA  #${read.get_block_number()} ${path}')
	}
	if t.last_file == path {
		t.last_data << data
		if pending == 0 {
			t.data[t.last_file] = t.last_data.clone()
			t.texts[path] = t.last_data.bytestr()
			if t.debug {
				println('TEXT  #${read.get_block_number()} ${t.last_data.bytestr()}')
			}
			t.last_file = ''
			t.last_data.clear()
		}
	}
}

fn (mut t TestReader) other_block(mut read Read, details string) {
	t.other << 'block:${read.block_number} special:${read.special} ${details}'
	if t.debug {
		println('OTHER #${read.get_block_number()} special:${read.special} ${details}')
	}
}

fn test_chunks_reader_moves_pending_bytes_in_order() {
	mut all := []u8{len: 1024}
	for i := 0; i < all.len; i++ {
		all[i] = u8(i % 251)
	}

	mut collector := &ChunksCollector{}
	mut chunk_reader := ChunksReader{
		read_block_fn: collector.collect
	}
	assert chunk_reader.read_blocks(all[0..700]) == .continue
	assert chunk_reader.pending == 188
	assert chunk_reader.read_blocks(all[700..]) == .continue
	assert chunk_reader.pending == 0
	assert collector.blocks.len == 2
	assert collector.blocks[0] == all[0..512]
	assert collector.blocks[1] == all[512..]
}

struct DiscardingReader {
mut:
	buffer voidptr
	blocks int
}

fn (mut r DiscardingReader) dir_block(mut _read Read, _size u64) {}

fn (mut r DiscardingReader) file_block(mut _read Read, _size u64) {}

fn (mut r DiscardingReader) other_block(mut _read Read, _details string) {}

fn (mut r DiscardingReader) data_block(mut _read Read, data []u8, _pending int) {
	assert data.data == r.buffer
	assert data.len == 512
	assert data[0] == 42
	r.blocks++
}

fn test_payload_blocks_borrow_the_reusable_buffer() {
	mut reader := &DiscardingReader{}
	mut untar := new_untar(reader)
	reader.buffer = unsafe { &untar.buffer[0] }
	untar.state = .data
	untar.size = 512 * 10000
	block := []u8{len: 512, init: 42}
	for _ in 0 .. 10000 {
		assert untar.read_single_block(block)! == .continue
	}
	assert reader.blocks == 10000
}

fn test_chunk_dispatch_borrows_the_reusable_buffer() {
	mut reader := &DiscardingReader{}
	read_block := fn [mut reader] (block []u8) !ReadResult {
		assert block.data == reader.buffer
		assert block.len == 512
		assert block[0] == 42
		reader.blocks++
		return .continue
	}
	mut chunks := ChunksReader{ read_block_fn: read_block }
	reader.buffer = unsafe { &chunks.buffer[0] }
	block := []u8{len: 512, init: 42}
	for _ in 0 .. 10000 {
		assert chunks.read_blocks(block) == .continue
	}
	assert reader.blocks == 10000
}

// Enum mappings, the Read accessors and the gzip entry points.

struct FixtureReader {
mut:
	dirs   []string
	files  map[string]u64
	texts  map[string]string
	others []string
}

fn (mut t FixtureReader) dir_block(mut read Read, _size u64) {
	t.dirs << read.get_path()
}

fn (mut t FixtureReader) file_block(mut read Read, size u64) {
	t.files[read.get_path()] = size
}

fn (mut t FixtureReader) data_block(mut read Read, data []u8, _pending int) {
	t.texts[read.get_path()] += data.bytestr()
}

fn (mut t FixtureReader) other_block(mut read Read, details string) {
	t.others << 'block:${read.block_number} special:${read.special} ${details}'
}

struct HeaderPair {
	raw  u8
	want BlockHeader
}

const block_header_pairs = [
	HeaderPair{`0`, .file},
	HeaderPair{`1`, .hard_link},
	HeaderPair{`2`, .sym_link},
	HeaderPair{`3`, .char_dev},
	HeaderPair{`4`, .block_dev},
	HeaderPair{`5`, .dir},
	HeaderPair{`6`, .fifo},
	HeaderPair{`L`, .long_name},
	HeaderPair{`g`, .global},
]

fn test_block_header_from_round_trips_every_known_byte() {
	for pair in block_header_pairs {
		got := BlockHeader.from(pair.raw) or {
			assert false, 'BlockHeader.from(${pair.raw}) failed: ${err}'
			BlockHeader.file
		}
		assert got == pair.want, 'from(${pair.raw}) = ${got}, want ${pair.want}'
		assert got.str() == pair.want.str(), 'str mismatch for ${got}'
	}
}

fn test_block_header_from_rejects_unknown_bytes() {
	// A NUL byte is what a data block carries at offset 156, which is why an
	// unknown typeflag has to be tolerated.
	for raw in [u8(0), `7`, `9`, `a`, `x`, `z`, 255]! {
		mut failed := false
		BlockHeader.from(raw) or { failed = true }
		assert failed, 'BlockHeader.from(${raw}) should fail'
	}
}

fn test_enum_string_forms_are_stable() {
	assert BlockSpecial.no.str() == 'no'
	assert BlockSpecial.blank_1.str() == 'blank_1'
	assert BlockSpecial.blank_2.str() == 'blank_2'
	assert BlockSpecial.ignore.str() == 'ignore'
	assert BlockSpecial.long_name.str() == 'long_name'
	assert BlockSpecial.global.str() == 'global'
	assert BlockSpecial.unknown.str() == 'unknown'

	assert ReadResult.continue.str() == 'continue'
	assert ReadResult.stop_early.str() == 'stop_early'
	assert ReadResult.end_of_file.str() == 'end_of_file'
	assert ReadResult.end_archive.str() == 'end_archive'
	assert ReadResult.overflow.str() == 'overflow'
}

fn test_read_defaults_are_empty() {
	r := Read{}
	assert r.get_path() == '', 'path "${r.get_path()}"'
	assert r.get_block_number() == 0, 'block number ${r.get_block_number()}'
	assert r.get_special() == .no, 'special ${r.get_special()}'
	assert r.get_mode() == 0, 'mode ${r.get_mode()}'
	assert r.stop_early == false
	assert r.str() == '(block_number:0 path: special:no stop_early:false)', 'str "${r.str()}"'
}

fn test_read_assembles_prefix_and_path() {
	mut buf := [512]u8{}
	for i, c in 'name.txt' {
		buf[i] = c
	}
	for i, c in 'some/prefix' {
		buf[345 + i] = c
	}

	mut with_separator := Read{}
	with_separator.set_short_path(buf, true)
	assert with_separator.get_path() == 'some/prefix/name.txt', 'path "${with_separator.get_path()}"'

	mut without_separator := Read{}
	without_separator.set_short_path(buf, false)
	assert without_separator.get_path() == 'some/prefixname.txt', 'path "${without_separator.get_path()}"'

	mut bare := [512]u8{}
	for i, c in 'only-name.txt' {
		bare[i] = c
	}
	mut no_prefix := Read{}
	no_prefix.set_short_path(bare, true)
	assert no_prefix.get_path() == 'only-name.txt', 'path "${no_prefix.get_path()}"'

	mut empty := Read{}
	empty.set_short_path([512]u8{}, true)
	assert empty.get_path() == '', 'path "${empty.get_path()}"'
}

fn test_read_path_stops_at_the_first_nul() {
	mut buf := [512]u8{}
	for i, c in 'first' {
		buf[i] = c
	}
	buf[5] = `-`
	buf[5] = 0
	for i, c in 'second' {
		buf[6 + i] = c
	}
	mut r := Read{}
	r.set_short_path(buf, true)
	assert r.get_path() == 'first', 'path "${r.get_path()}"'
}

fn test_untar_str_reports_the_last_read() {
	// NOTE: the leading '&' comes from the @[heap] attribute on Untar. Pinned as
	// measured rather than assumed.
	mut u := new_untar(&FixtureReader{})
	assert u.str() == '&max_blocks:0 last_read:(block_number:0 path: special:no stop_early:false)', 'str "${u.str()}"'
}

fn test_untar_reads_the_golden_fixture_through_the_decompressor() {
	gz := os.read_bytes('${@VMODROOT}/vlib/archive/tar/testdata/life.tar.gz') or {
		assert false, 'cannot read fixture: ${err}'
		[]u8{}
	}
	assert gz.len > 0

	mut reader := &FixtureReader{}
	mut d := new_decompressor(new_untar(reader))
	result := d.read_all(gz) or {
		assert false, 'read_all failed: ${err}'
		ReadResult.overflow
	}
	assert result == .end_archive, 'read_all result ${result}'
	assert reader.files.len == 3, 'files ${reader.files.len}'

	mut chunk_reader := &FixtureReader{}
	mut d2 := new_decompressor(new_untar(chunk_reader))
	chunk_result := d2.read_chunks(gz) or {
		assert false, 'read_chunks failed: ${err}'
		ReadResult.overflow
	}
	assert chunk_result == .end_archive, 'read_chunks result ${chunk_result}'
	assert chunk_reader.files.len == 3, 'files ${chunk_reader.files.len}'
	assert chunk_reader.texts.len == 3, 'texts ${chunk_reader.texts.len}'
}

fn test_read_tar_file_reports_missing_files() {
	mut reader := &FixtureReader{}
	mut msg := ''
	read_tar_file('${@VMODROOT}/vlib/archive/tar/testdata/does-not-exist.tar', reader) or {
		msg = err.msg()
	}
	assert msg.starts_with('failed to open file'), 'msg "${msg}"'

	read_tar_gz_file('${@VMODROOT}/vlib/archive/tar/testdata/does-not-exist.tar.gz', reader) or {
		msg = err.msg()
	}
	assert msg.starts_with('failed to open file'), 'msg "${msg}"'
}

fn test_read_tar_gz_file_rejects_a_plain_tar() {
	mut reader := &FixtureReader{}
	mut msg := ''
	read_tar_gz_file('${@VMODROOT}/vlib/archive/tar/testdata/gnu.tar', reader) or {
		msg = err.msg()
	}
	assert msg == 'invalid gzip stream: bad magic', 'msg "${msg}"'
}

fn test_debug_reader_walks_a_real_archive_without_failing() {
	mut reader := new_debug_reader()
	read_tar_file('${@VMODROOT}/vlib/archive/tar/testdata/file-and-dir.tar', reader) or {
		assert false, 'unexpected error: ${err}'
	}
}

// Each synthetic block is built in memory so the checksum, the size fields, the prefix
// split, the long-name path and the failure modes can be pinned exactly.

fn sb_octal(mut b []u8, pos int, digits int, v u64) {
	mut n := v
	mut i := digits - 2
	for {
		b[pos + i] = u8(`0` + (n % 8))
		n /= 8
		if n == 0 {
			break
		}
		if i == 0 {
			break
		}
		i--
	}
}

fn sb_checksum(mut b []u8) {
	mut v := u64(0)
	for n in 0 .. 512 {
		if n < 148 || n > 155 {
			v += b[n]
		} else {
			v += 0x20
		}
	}
	sb_octal(mut b, 148, 8, v)
}

fn sb_header(name string, typeflag u8, size u64) []u8 {
	return sb_header_with_prefix('', name, typeflag, size)
}

fn sb_header_mode(name string, typeflag u8, size u64, mode u64) []u8 {
	mut b := sb_header(name, typeflag, size)
	for i in 100 .. 108 {
		b[i] = 0
	}
	sb_octal(mut b, 100, 8, mode)
	sb_checksum(mut b)
	return b
}

fn sb_header_with_prefix(prefix string, name string, typeflag u8, size u64) []u8 {
	mut b := []u8{len: 512}
	for i, c in name {
		b[i] = c
	}
	sb_octal(mut b, 100, 8, 0o644)
	sb_octal(mut b, 108, 8, 0)
	sb_octal(mut b, 116, 8, 0)
	sb_octal(mut b, 124, 12, size)
	sb_octal(mut b, 136, 12, 0)
	b[156] = typeflag
	b[257] = `u`
	b[258] = `s`
	b[259] = `t`
	b[260] = `a`
	b[261] = `r`
	b[263] = `0`
	b[264] = `0`
	for i, c in prefix {
		b[345 + i] = c
	}
	sb_checksum(mut b)
	return b
}

fn sb_data(s string) []u8 {
	mut b := []u8{len: 512}
	for i, c in s {
		b[i] = c
	}
	return b
}

fn sb_fill(c u8, n int) []u8 {
	mut b := []u8{len: 512}
	for i in 0 .. n {
		b[i] = c
	}
	return b
}

const sb_blank = []u8{len: 512}

fn sb_concat(blocks [][]u8) []u8 {
	mut all := []u8{cap: blocks.len * 512}
	for b in blocks {
		all << b
	}
	return all
}

struct SyntheticReader {
	SyntheticResult
mut:
	stop_after_file bool
}

fn (mut t SyntheticReader) dir_block(mut read Read, _size u64) {
	t.dirs << read.get_path()
	t.modes[read.get_path()] = read.get_mode()
}

fn (mut t SyntheticReader) file_block(mut read Read, size u64) {
	t.files[read.get_path()] = size
	t.modes[read.get_path()] = read.get_mode()
	if t.stop_after_file {
		read.stop_early = true
	}
}

fn (mut t SyntheticReader) data_block(mut read Read, data []u8, _pending int) {
	if data.len > 0 {
		t.texts[read.get_path()] += data.bytestr()
	}
}

fn (mut t SyntheticReader) other_block(mut read Read, details string) {
	t.others << 'block:${read.block_number} special:${read.special} ${details}'
}

struct SyntheticResult {
mut:
	dirs   []string
	files  map[string]u64
	texts  map[string]string
	others []string
	modes  map[string]u32
	result ReadResult
}

fn sb_read(blocks [][]u8) !SyntheticResult {
	mut reader := &SyntheticReader{}
	mut untar := new_untar(reader)
	reader.result = untar.read_all_blocks(sb_concat(blocks))!
	return reader.SyntheticResult
}

const sb_long_name = 'life/Animalia/Chordata/Mammalia/Primates_Haplorhini_Simiiformes/Hominidae_Homininae_Hominini/Homo/Homo sapiens.txt'

pub fn test_synthetic_archive_with_one_file() {
	res := sb_read([
		sb_header('hello.txt', `0`, 5),
		sb_data('hello'),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.result == .end_archive, 'result ${res.result}'
	assert res.dirs == [], 'dirs ${res.dirs}'
	assert res.files['hello.txt'] == 5, 'file size'
	assert res.texts['hello.txt'] == 'hello', 'text "${res.texts['hello.txt']}"'
	assert res.others == [
		'block:3 special:blank_1 continue',
		'block:4 special:blank_2 end_archive',
	], 'others ${res.others}'
}

pub fn test_synthetic_archive_with_a_directory_and_empty_file() {
	res := sb_read([
		sb_header('dir/', `5`, 0),
		sb_header('a.txt', `0`, 3),
		sb_data('abc'),
		sb_header('b.txt', `0`, 0),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.result == .end_archive, 'result ${res.result}'
	assert res.dirs == ['dir/'], 'dirs ${res.dirs}'
	assert res.files.len == 2, 'files ${res.files.len}'
	assert res.files['a.txt'] == u64(3)
	assert res.files['b.txt'] == u64(0)
	assert res.texts['a.txt'] == 'abc', 'text "${res.texts['a.txt']}"'
	assert 'b.txt' !in res.texts, 'an empty file must not produce a data block'
	assert res.others.len == 2, 'others ${res.others}'
}

pub fn test_synthetic_archive_with_a_prefixed_file() {
	res := sb_read([
		sb_header_with_prefix('some/prefix', 'name.txt', `0`, 2),
		sb_data('hi'),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.files['some/prefix/name.txt'] == u64(2), 'files ${res.files.keys()}'
	assert res.texts['some/prefix/name.txt'] == 'hi'
}

pub fn test_synthetic_archive_with_a_prefixed_directory() {
	// Directories join prefix and name with '/' like files do (Go:
	// prefix + '/' + name for every typeflag). Regression test for #30478.
	res := sb_read([
		sb_header_with_prefix('some/prefix', 'name/', `5`, 0),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.dirs == ['some/prefix/name/'], 'dirs ${res.dirs}'
}

pub fn test_synthetic_archive_exposes_the_header_mode() {
	res := sb_read([
		sb_header_mode('dir/', `5`, 0, 0o750),
		sb_header_mode('run.sh', `0`, 1, 0o755),
		sb_data('x'),
		sb_header_mode('none', `0`, 0, 0),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.modes['dir/'] == u32(0o750), 'dir mode ${res.modes['dir/']:o}'
	assert res.modes['run.sh'] == u32(0o755), 'file mode ${res.modes['run.sh']:o}'
	assert res.modes['none'] == u32(0), 'empty mode ${res.modes['none']}'
}

pub fn test_synthetic_archive_with_a_gnu_long_name() {
	long_name_size := u64(sb_long_name.len + 1)
	res := sb_read([
		sb_header('././@LongLink', `L`, long_name_size),
		sb_data(sb_long_name),
		sb_header('trunc', `0`, 35),
		sb_data('https://en.wikipedia.org/wiki/Human'),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert sb_long_name.len > 100, 'the long name must exceed the 100 byte name field'
	assert res.files[sb_long_name] == u64(35), 'files ${res.files.keys()}'
	assert res.texts[sb_long_name] == 'https://en.wikipedia.org/wiki/Human', 'text "${res.texts[sb_long_name]}"'
	assert res.others.len == 4, 'others ${res.others}'
	assert res.others[0] == 'block:1 special:long_name size:${long_name_size}', 'others[0] ${res.others[0]}'
	assert res.others[1] == 'block:2 special:long_name data_part:${long_name_size}', 'others[1] ${res.others[1]}'
}

pub fn test_synthetic_archive_with_special_block_types() {
	res := sb_read([
		sb_header('link', `1`, 0),
		sb_header('symlink', `2`, 0),
		sb_header('cdev', `3`, 0),
		sb_header('bdev', `4`, 0),
		sb_header('fifo', `6`, 0),
		sb_header('glob', `g`, 0),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.files.len == 0, 'files ${res.files.len}'
	assert res.dirs == [], 'dirs ${res.dirs}'
	assert res.others == [
		'block:1 special:ignore hard_link',
		'block:2 special:ignore sym_link',
		'block:3 special:ignore char_dev',
		'block:4 special:ignore block_dev',
		'block:5 special:ignore fifo',
		'block:6 special:global size:0',
		'block:7 special:blank_1 continue',
		'block:8 special:blank_2 end_archive',
	], 'others ${res.others}'
}

pub fn test_synthetic_archive_with_an_unknown_typeflag() {
	// NOTE: an unknown typeflag leaves state at header, so the data block that
	// follows is read as another header instead of as payload. Pinned as-is.
	res := sb_read([
		sb_header('weird', `x`, 7),
		sb_data('payload'),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.files.len == 0, 'files ${res.files.len}'
	assert res.others == [
		'block:1 special:unknown size:7',
		'block:2 special:unknown size:0',
		'block:3 special:blank_1 continue',
		'block:4 special:blank_2 end_archive',
	], 'others ${res.others}'
}

pub fn test_synthetic_archive_spanning_two_data_blocks() {
	res := sb_read([
		sb_header('big.bin', `0`, 600),
		sb_fill(`a`, 512),
		sb_fill(`b`, 88),
		sb_blank,
		sb_blank,
	]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.files['big.bin'] == u64(600), 'file size'
	assert res.texts['big.bin'].len == 600, 'text len ${res.texts['big.bin'].len}'
	assert res.texts['big.bin'][0] == `a`
	assert res.texts['big.bin'][511] == `a`
	assert res.texts['big.bin'][512] == `b`
	assert res.texts['big.bin'][599] == `b`
}

pub fn test_synthetic_archive_with_one_blank_block_is_end_of_file() {
	res := sb_read([sb_blank]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.result == .end_of_file, 'result ${res.result}'
	assert res.others == ['block:1 special:blank_1 continue'], 'others ${res.others}'
}

pub fn test_synthetic_archive_with_no_blocks_is_end_of_file() {
	res := sb_read([]) or {
		assert false, 'unexpected error: ${err}'
		SyntheticResult{}
	}
	assert res.result == .end_of_file, 'result ${res.result}'
	assert res.others == [], 'others ${res.others}'
}

pub fn test_synthetic_archive_rejects_a_broken_file_checksum() {
	mut bad := sb_header('bad.txt', `0`, 1)
	bad[0] = `B`
	mut reader := &SyntheticReader{}
	mut untar := new_untar(reader)
	mut msg := ''
	untar.read_all_blocks(sb_concat([bad, sb_blank, sb_blank])) or { msg = err.msg() }
	assert msg == 'Checksum error file reading:(block_number:1 path: special:no stop_early:false)', 'msg "${msg}"'
}

pub fn test_synthetic_archive_rejects_a_broken_directory_checksum() {
	mut bad := sb_header('dir/', `5`, 0)
	bad[1] = `x`
	mut reader := &SyntheticReader{}
	mut untar := new_untar(reader)
	mut msg := ''
	untar.read_all_blocks(sb_concat([bad, sb_blank, sb_blank])) or { msg = err.msg() }
	assert msg == 'Checksum error: directory reading:(block_number:1 path: special:no stop_early:false)', 'msg "${msg}"'
}

pub fn test_synthetic_archive_rejects_a_broken_link_and_device_checksum() {
	for typeflag in [`1`, `2`, `3`, `4`, `6`] {
		mut bad := sb_header('link', typeflag, 0)
		bad[0] = `B`
		mut reader := &SyntheticReader{}
		mut untar := new_untar(reader)
		mut msg := ''
		untar.read_all_blocks(sb_concat([bad, sb_blank, sb_blank])) or { msg = err.msg() }
		assert msg.starts_with('Checksum error'), 'typeflag ${typeflag} msg "${msg}"'
	}
}

pub fn test_synthetic_archive_rejects_block_size_errors() {
	mut reader := &SyntheticReader{}
	mut untar := new_untar(reader)
	mut msg := ''
	data := []u8{len: 1023}
	untar.read_single_block(data[..511]) or { msg = err.msg() }
	assert msg == 'data_block size is not 512', 'msg "${msg}"'
	untar.read_single_block(data[..513]) or { msg = err.msg() }
	assert msg == 'data_block size is not 512', 'msg "${msg}"'
	untar.read_all_blocks(data) or { msg = err.msg() }
	assert msg == 'data_blocks size is not a multiple of 512', 'msg "${msg}"'
}

pub fn test_synthetic_archive_stops_early_on_request() {
	mut reader := &SyntheticReader{
		stop_after_file: true
	}
	mut untar := new_untar(reader)
	blocks := sb_concat([
		sb_header('a.txt', `0`, 1),
		sb_data('a'),
		sb_header('b.txt', `0`, 1),
		sb_data('b'),
		sb_blank,
		sb_blank,
	])
	result := untar.read_all_blocks(blocks) or {
		assert false, 'unexpected error: ${err}'
		ReadResult.overflow
	}
	assert result == .stop_early, 'result ${result}'
	assert reader.files.len == 1, 'files ${reader.files.len}'
	assert reader.files['a.txt'] == u64(1)
	assert 'b.txt' !in reader.files, 'reading must stop after the first file'
}
