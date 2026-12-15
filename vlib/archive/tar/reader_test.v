module tar

import os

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
