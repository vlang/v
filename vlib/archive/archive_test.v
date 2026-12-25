// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module archive

import archive.tar
import archive.zip
import bytes
import compress.gzip
import os
import time

fn temp_test_dir(label string) string {
	return os.join_path(os.temp_dir(), 'v_archive_${label}_${os.getpid()}_${time.now().unix_nano()}')
}

fn open_fails(data []u8, options Options) bool {
	_ = open_with_options(data, options) or { return true }
	return false
}

fn extract_fails(a Archive, name string) bool {
	_ = a.extract(name) or { return true }
	return false
}

fn info_fails(a Archive, name string) bool {
	_ = a.info(name) or { return true }
	return false
}

fn extract_all_fails(a Archive, dir string) bool {
	a.extract_all(dir) or { return true }
	return false
}

fn zip_bytes(entries []zip.WriteEntry) []u8 {
	return zip.write(entries) or { panic(err) }
}

fn tar_bytes(entries []zip.WriteEntry) []u8 {
	mut buf := bytes.new_buffer()
	mut w := tar.new_writer(&buf, tar.WriterOptions{})
	for entry in entries {
		if entry.name.ends_with('/') {
			w.add_dir(entry.name.trim_right('/')) or { panic(err) }
		} else {
			w.add_file(entry.name, entry.data) or { panic(err) }
		}
	}
	w.close() or { panic(err) }
	return buf.bytes()
}

fn test_detect_format() {
	assert detect_format(zip_bytes([zip.WriteEntry{'a.txt', 'a'.bytes()}])) == .zip
	assert detect_format(zip_bytes([])) == .zip
	assert detect_format(tar_bytes([zip.WriteEntry{'a.txt', 'a'.bytes()}])) == .tar
	plain := tar_bytes([zip.WriteEntry{'a.txt', 'a'.bytes()}])
	assert detect_format(gzip.compress(plain)!) == .gzip_tar
	assert detect_format([u8(0x37), 0x7a, 0xbc, 0xaf, 0x27, 0x1c, 0, 0]) == .seven_zip
	assert detect_format([]u8{}) == .unknown
	assert detect_format('plain text, not an archive'.bytes()) == .unknown
	assert detect_format([]u8{len: 512}) == .unknown
}

fn test_open_zip_list_find_extract() {
	data := zip_bytes([
		zip.WriteEntry{'src/main.v', 'module main'.bytes()}
		zip.WriteEntry{'README.md', 'hello'.bytes()}
		zip.WriteEntry{'src/data.bin', [u8(0), 1, 2, 3]}
	])
	a := open(data)!
	assert a.format == .zip
	assert a.list() == ['src/main.v', 'README.md', 'src/data.bin']
	assert a.find('src/') == ['src/main.v', 'src/data.bin']
	assert a.find('missing') == []
	info := a.info('src/data.bin')!
	assert info.size == 4 && !info.is_dir
	assert a.extract('src/main.v')! == 'module main'.bytes()
	assert a.extract('src/data.bin')! == [u8(0), 1, 2, 3]
	assert a.extract('src\\main.v')! == 'module main'.bytes()
	assert a.extract('README.md')! == 'hello'.bytes()
	assert extract_fails(a, 'does-not-exist.txt')
}

fn test_open_tar_and_gzip_tar() {
	entries := [
		zip.WriteEntry{'pkg/a.txt', 'alpha'.bytes()}
		zip.WriteEntry{'pkg/b.txt', 'beta'.bytes()}
	]
	for data in [tar_bytes(entries), gzip.compress(tar_bytes(entries))!] {
		a := open(data)!
		assert a.format == .tar || a.format == .gzip_tar
		assert a.list().len == 2
		assert a.find('a.txt') == ['pkg/a.txt']
		assert a.extract('pkg/a.txt')! == 'alpha'.bytes()
		assert a.extract('pkg/b.txt')! == 'beta'.bytes()
		assert a.info('pkg/b.txt')!.size == 4
	}
}

fn test_extract_all_zip_and_tar() {
	entries := [
		zip.WriteEntry{'dir/', []u8{}}
		zip.WriteEntry{'dir/hello.txt', 'zip or tar'.bytes()}
	]
	for data in [zip_bytes(entries), tar_bytes(entries), gzip.compress(tar_bytes(entries))!] {
		dest := temp_test_dir('all')
		a := open(data)!
		a.extract_all(dest)!
		got := os.read_file(os.join_path(dest, 'dir', 'hello.txt'))!
		assert got == 'zip or tar'
		// Existing files are not overwritten.
		assert extract_all_fails(a, dest)
		os.rmdir_all(dest) or {}
	}
}

// zip_with_raw_name patches the local and central directory names of a valid
// single-entry ZIP, allowing hostile names to be tested.
fn zip_with_raw_name(name string) []u8 {
	base_name := 'good.txt'
	assert name.len == base_name.len
	data := zip_bytes([zip.WriteEntry{base_name, 'bad'.bytes()}])
	return data.bytestr().replace(base_name, name).bytes()
}

// tar_with_raw_name patches the name field of the first tar header and
// recomputes its checksum.
fn tar_with_raw_name(name string) []u8 {
	mut data := tar_bytes([zip.WriteEntry{'a.txt', 'bad'.bytes()}])
	assert name.len <= 100
	for i := 0; i < 100; i++ {
		data[i] = 0
	}
	for i, ch in name.bytes() {
		data[i] = ch
	}
	for i := 148; i < 156; i++ {
		data[i] = ` `
	}
	mut sum := u64(0)
	for b in data[..512] {
		sum += u64(b)
	}
	mut v := sum
	for i := 5; i >= 0; i-- {
		data[148 + i] = u8(`0` + int(v & 7))
		v >>= 3
	}
	data[154] = 0
	data[155] = ` `
	return data
}

fn test_path_traversal() {
	assert open_fails(zip_with_raw_name('../escap'), Options{})
	assert open_fails(zip_with_raw_name('/abs.txt'), Options{})
	assert open_fails(zip_with_raw_name('C:/evill'), Options{})
	assert open_fails(zip_with_raw_name('..\\evill'), Options{})
	assert open_fails(tar_with_raw_name('../escape.txt'), Options{})
	assert open_fails(tar_with_raw_name('/escape.txt'), Options{})
	good := open(zip_bytes([zip.WriteEntry{'safe.txt', 'ok'.bytes()}]))!
	assert extract_fails(good, '../safe.txt')
	assert info_fails(good, '..\\safe.txt')
}

fn test_extract_all_confinement() {
	dest := temp_test_dir('confine')
	outside := temp_test_dir('outside')
	defer {
		os.rmdir_all(dest) or {}
		os.rmdir_all(outside) or {}
	}
	os.mkdir_all(outside)!
	$if windows {
		return
	} $else {
		os.mkdir_all(dest)!
		os.symlink(outside, os.join_path(dest, 'link'))!
		data := zip_bytes([zip.WriteEntry{'link/evil.txt', 'escaped'.bytes()}])
		a := open(data)!
		assert extract_all_fails(a, dest)
		assert !os.exists(os.join_path(outside, 'evil.txt'))
	}
}

fn test_limits_and_ratio_bombs() {
	zeros := []u8{len: 64 * 1024}
	zip_bomb := zip_bytes([zip.WriteEntry{'zeros.bin', zeros}])
	assert open(zip_bomb)!.extract('zeros.bin')! == zeros
	assert open_fails(zip_bomb, Options{
		max_ratio:       10
		min_ratio_input: 1
	})
	assert open_fails(zip_bomb, Options{
		max_entry_size: 1024
	})
	assert open_fails(zip_bomb, Options{
		max_total_size: 1024
	})
	two := zip_bytes([zip.WriteEntry{'a', 'x'.bytes()}, zip.WriteEntry{'b', 'y'.bytes()}])
	assert open_fails(two, Options{
		max_entries: 1
	})
	assert open_fails(zip_bomb, Options{
		max_entries: 0
	})
	tar_bomb := gzip.compress(tar_bytes([zip.WriteEntry{'zeros.bin', zeros}]))!
	assert open(tar_bomb)!.extract('zeros.bin')! == zeros
	assert open_fails(tar_bomb, Options{
		max_ratio:       10
		min_ratio_input: 1
	})
	assert open_fails(tar_bomb, Options{
		max_entry_size: 1024
	})
}

fn test_unsupported_and_malformed() {
	assert open_fails([u8(0x37), 0x7a, 0xbc, 0xaf, 0x27, 0x1c], Options{})
	assert open_fails('not an archive'.bytes(), Options{})
	plain := tar_bytes([zip.WriteEntry{'a.txt', 'a'.bytes()}])
	gzip_data := gzip.compress(plain)!
	assert open_fails(gzip_data[..gzip_data.len - 2], Options{})
	assert open_fails(plain[..100], Options{})
}
