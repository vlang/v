// Coverage for the szip entry API that szip_test.v does not reach. That file
// exercises zip_files, zip_folder, extract_zip_to_dir and read_entry_buf only;
// nothing touches open_entry by name, write_entry, create_entry,
// extract_entry, read_entry, index, is_dir, size or crc32.
//
// The crc32 assertions compare the archive's stored checksum against
// hash.crc32, an independent CRC-32 implementation in the same tree, and
// against the published CRC-32/ISO-HDLC check value for "123456789". The
// digests were measured first and then confirmed against zlib.crc32.
//
// Everything runs inside a private directory under os.temp_dir() and is
// removed on the way out. szip_test.v moves the process working directory,
// so this file never relies on it.
import compress.szip
import hash.crc32
import os

fn literal_bytes(text string) []u8 {
	// These tests only read the bytes of static string literals.
	return unsafe { text.str.vbytes(text.len) }
}

// EntrySpec is one archive entry to write.
struct EntrySpec {
	name    string
	payload []u8
	dir     bool
}

const entry_specs = [
	EntrySpec{
		name:    'a.txt'
		payload: 'hello szip'.bytes()
	},
	EntrySpec{
		name:    'b.bin'
		payload: []u8{len: 300, init: `x`}
	},
	EntrySpec{
		name:    'c.empty'
		payload: []u8{}
	},
	EntrySpec{
		name:    'd.bin'
		payload: [u8(0xff), 0x00, 0xff]
	},
	EntrySpec{
		name: 'sub/'
		dir:  true
	},
]

// crc32_check_value is the published CRC-32/ISO-HDLC check value for the
// ASCII string "123456789". It anchors the whole family of crc32 assertions.
const crc32_check_value = u32(0xcbf43926)
const entry_fixture_root = os.join_path(os.temp_dir(), 'vcov_szip_${os.getpid()}_entries')
const entry_fixture_path = os.join_path(entry_fixture_root, 'entries.zip')

fn testsuite_begin() {
	if os.exists(entry_fixture_root) {
		os.rmdir_all(entry_fixture_root) or { panic(err) }
	}
	os.mkdir_all(entry_fixture_root) or { panic(err) }
	make_archive(entry_fixture_path)
}

fn testsuite_end() {
	os.rmdir_all(entry_fixture_root) or {}
}

fn open_entry_fixture() &szip.Zip {
	return szip.open(entry_fixture_path, .no_compression, .read_only) or { panic(err) }
}

// make_archive writes entry_specs into `path` in a fresh archive.
fn make_archive(path string) {
	mut z := szip.open(path, .no_compression, .write) or { panic(err) }
	for spec in entry_specs {
		z.open_entry(spec.name) or { panic(err) }
		if !spec.dir {
			z.write_entry(spec.payload) or { panic(err) }
		}
		z.close_entry()
	}
	z.close()
}

// read_entry allocates a buffer the caller has to release, so the bytes are
// copied out and the allocation freed before returning.
fn read_entry_bytes(mut z szip.Zip) []u8 {
	raw := z.read_entry() or { panic(err) }
	size := int(z.size())
	out := unsafe { &u8(raw).vbytes(size).clone() }
	unsafe { free(raw) }
	return out
}

fn specs_by_name() map[string]EntrySpec {
	mut m := map[string]EntrySpec{}
	for spec in entry_specs {
		m[spec.name] = spec
	}
	return m
}

fn test_crc32_check_value_matches_the_published_one() {
	assert crc32.sum(literal_bytes('123456789')) == crc32_check_value
}

fn test_write_entry_then_read_entry_roundtrip() {
	mut z := open_entry_fixture()
	total := z.total() or { panic(err) }
	assert total == entry_specs.len

	for i in 0 .. total {
		z.open_entry_by_index(i) or { panic(err) }
		spec := entry_specs[i]

		assert z.name() == spec.name, 'entry ${i}'
		idx := z.index() or { panic(err) }
		assert idx == i, 'entry ${i} reported index ${idx}'
		assert z.size() == u64(spec.payload.len), 'entry ${spec.name}'

		if spec.dir {
			assert z.is_dir() or { panic(err) }, 'entry ${spec.name} should be a directory'
		} else {
			assert !(z.is_dir() or { panic(err) }), 'entry ${spec.name} should be a file'
		}

		assert z.crc32() == crc32.sum(spec.payload), 'entry ${spec.name}'
		assert read_entry_bytes(mut z) == spec.payload, 'entry ${spec.name}'

		z.close_entry()
	}
	z.close()
}

fn test_crc32_matches_hash_crc32_for_every_entry() {
	by_name := specs_by_name()
	mut z := open_entry_fixture()
	total := z.total() or { panic(err) }
	for i in 0 .. total {
		z.open_entry_by_index(i) or { panic(err) }
		name := z.name()
		assert name in by_name, 'unexpected entry ${name}'
		assert z.crc32() == crc32.sum(by_name[name].payload), 'entry ${name}'
		z.close_entry()
	}
	z.close()
}

fn test_empty_entry_has_zero_size_and_crc() {
	mut z := open_entry_fixture()
	z.open_entry('c.empty') or { panic(err) }
	assert z.size() == 0
	assert z.crc32() == 0
	assert read_entry_bytes(mut z) == []u8{}
	z.close_entry()
	z.close()
}

fn test_directory_entry_is_reported_as_a_directory() {
	mut z := open_entry_fixture()
	z.open_entry('sub/') or { panic(err) }
	assert z.is_dir() or { panic(err) }
	assert z.size() == 0
	assert z.crc32() == 0
	assert z.name() == 'sub/'
	z.close_entry()

	z.open_entry('a.txt') or { panic(err) }
	assert !(z.is_dir() or { panic(err) })
	z.close_entry()
	z.close()
}

fn test_open_entry_by_name_in_read_mode() {
	mut z := open_entry_fixture()
	z.open_entry('b.bin') or { panic(err) }
	assert z.name() == 'b.bin'
	assert z.size() == 300
	expected := []u8{len: 300, init: `x`}
	assert z.crc32() == crc32.sum(expected)
	assert read_entry_bytes(mut z) == expected
	z.close_entry()
	z.close()
}

fn test_create_entry_from_a_file_on_disk() {
	archive := os.join_path(entry_fixture_root, 'c.zip')
	os.cp(entry_fixture_path, archive) or { panic(err) }

	source := os.join_path(entry_fixture_root, 'source.dat')
	text := 'created from a file'
	os.write_file(source, text) or { panic(err) }

	mut z := szip.open(archive, .no_compression, .append) or { panic(err) }
	z.open_entry('from_file.txt') or { panic(err) }
	z.create_entry(source) or { panic(err) }
	z.close_entry()
	z.close()

	mut r := szip.open(archive, .no_compression, .read_only) or { panic(err) }
	total := r.total() or { panic(err) }
	assert total == entry_specs.len + 1

	r.open_entry('from_file.txt') or { panic(err) }
	expected := literal_bytes(text)
	assert r.size() == u64(expected.len)
	assert r.crc32() == crc32.sum(expected)
	assert read_entry_bytes(mut r) == expected
	r.close_entry()
	r.close()
}

fn test_extract_entry_to_a_file() {
	target := os.join_path(entry_fixture_root, 'extracted.txt')

	mut z := open_entry_fixture()
	z.open_entry('a.txt') or { panic(err) }
	z.extract_entry(target) or { panic(err) }
	z.close_entry()
	z.close()

	assert os.exists(target)
	assert os.read_file(target) or { panic(err) } == 'hello szip'
}

fn test_append_mode_adds_an_entry_after_the_existing_ones() {
	archive := os.join_path(entry_fixture_root, 'a.zip')
	os.cp(entry_fixture_path, archive) or { panic(err) }

	mut z := szip.open(archive, .no_compression, .append) or { panic(err) }
	z.open_entry('zzz.txt') or { panic(err) }
	payload := literal_bytes('appended')
	z.write_entry(payload) or { panic(err) }
	z.close_entry()
	z.close()

	mut r := szip.open(archive, .no_compression, .read_only) or { panic(err) }
	total := r.total() or { panic(err) }
	assert total == entry_specs.len + 1

	r.open_entry_by_index(total - 1) or { panic(err) }
	assert r.name() == 'zzz.txt'
	idx := r.index() or { panic(err) }
	assert idx == total - 1
	assert read_entry_bytes(mut r) == payload
	r.close_entry()
	r.close()
}

fn test_write_entry_accepts_a_leading_0xff_byte() {
	mut z := open_entry_fixture()
	z.open_entry('d.bin') or { panic(err) }
	got := read_entry_bytes(mut z)
	assert got == [u8(0xff), 0x00, 0xff]
	assert z.crc32() == crc32.sum([u8(0xff), 0x00, 0xff])
	z.close_entry()
	z.close()
}

fn test_open_rejects_an_empty_archive_name() {
	szip.open('', .no_compression, .write) or {
		assert err.msg() == 'szip: name of file empty'
		return
	}
	assert false, 'an empty archive name was accepted'
}

fn test_open_entry_with_an_unknown_name_returns_an_error() {
	mut z := open_entry_fixture()
	defer { z.close() }
	if _ := z.open_entry('missing.txt') {
		assert false, 'an unknown archive entry must not open'
	} else {
		assert err.msg() == 'szip: cannot open archive entry'
	}
	assert z.name() == ''
	assert z.size() == 0

	mut isdir_msg := 'no error'
	z.is_dir() or { isdir_msg = err.msg() }
	assert isdir_msg == 'szip: cannot check entry type'

	mut index_msg := 'no error'
	z.index() or { index_msg = err.msg() }
	assert index_msg == 'szip: cannot get current index of zip entry'
}

fn test_read_entry_into_copies_checked_bytes() {
	mut z := open_entry_fixture()
	defer {
		z.close()
	}
	z.open_entry('a.txt') or { panic(err) }
	mut buf := []u8{len: 16}
	n := z.read_entry_into(mut buf)!
	assert n == 'hello szip'.len
	assert buf[..n].bytestr() == 'hello szip'
	z.close_entry()

	z.open_entry('c.empty') or { panic(err) }
	assert z.read_entry_into(mut buf)! == 0
	z.close_entry()

	z.open_entry('b.bin') or { panic(err) }
	mut exact := []u8{len: 300}
	assert z.read_entry_into(mut exact)! == 300
	assert exact.all(it == `x`)
	z.close_entry()

	z.open_entry('b.bin') or { panic(err) }
	mut small := []u8{len: 299}
	if _ := z.read_entry_into(mut small) {
		assert false, 'undersized buffer must fail'
	} else {
		assert err.msg().contains('cannot read properly data from entry')
	}
	mut empty := []u8{}
	if _ := z.read_entry_into(mut empty) {
		assert false, 'empty buffer must fail for a non-empty entry'
	} else {
		assert err.msg().contains('cannot read properly data from entry')
	}
}
