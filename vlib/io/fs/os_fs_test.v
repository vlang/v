module fs

import io
import os
import time

// Generic conformance helpers turn interface satisfaction into a compile-time
// check: if a type stops implementing an interface, the `$else` branch calls
// an undefined function and compilation fails.
fn assert_os_fs_interfaces[T]() {
	$if T is FS {
	} $else {
		os_fs_missing_fs[T]()
	}
	$if T is ReadFileFS {
	} $else {
		os_fs_missing_read_file_fs[T]()
	}
	$if T is ReadDirFS {
	} $else {
		os_fs_missing_read_dir_fs[T]()
	}
	$if T is StatFS {
	} $else {
		os_fs_missing_stat_fs[T]()
	}
	$if T is GlobFS {
	} $else {
		os_fs_missing_glob_fs[T]()
	}
	$if T is SubFS {
	} $else {
		os_fs_missing_sub_fs[T]()
	}
	$if T is WriteFileFS {
	} $else {
		os_fs_missing_write_file_fs[T]()
	}
	$if T is CreateFS {
	} $else {
		os_fs_missing_create_fs[T]()
	}
}

fn assert_os_file_interfaces[T]() {
	$if T is File {
	} $else {
		os_file_missing_file[T]()
	}
	$if T is ReadDirFile {
	} $else {
		os_file_missing_read_dir_file[T]()
	}
	$if T is io.Reader {
	} $else {
		os_file_missing_reader[T]()
	}
	$if T is io.Writer {
	} $else {
		os_file_missing_writer[T]()
	}
	$if T is io.ReaderWriter {
	} $else {
		os_file_missing_reader_writer[T]()
	}
	$if T is io.Seeker {
	} $else {
		os_file_missing_seeker[T]()
	}
	$if T is io.RandomReader {
	} $else {
		os_file_missing_random_reader[T]()
	}
	$if T is io.RandomWriter {
	} $else {
		os_file_missing_random_writer[T]()
	}
	$if T is io.Peeker {
	} $else {
		os_file_missing_peeker[T]()
	}
	$if T is io.ByteReader {
	} $else {
		os_file_missing_byte_reader[T]()
	}
	$if T is io.StringWriter {
	} $else {
		os_file_missing_string_writer[T]()
	}
	$if T is io.Flusher {
	} $else {
		os_file_missing_flusher[T]()
	}
	$if T is io.Closer {
	} $else {
		os_file_missing_closer[T]()
	}
}

fn assert_file_info_interfaces[T]() {
	$if T is FileInfo {
	} $else {
		info_missing_file_info[T]()
	}
}

fn os_fs_entry_names(entries []DirEntry) []string {
	mut names := []string{cap: entries.len}
	for entry in entries {
		names << entry.name()
	}
	return names
}

struct OsFSWalkCollector {
mut:
	visits []string
}

fn (mut c OsFSWalkCollector) cb(p string, _ os.WalkDirEntry) os.WalkDirAction {
	c.visits << p
	return .proceed
}

fn new_test_os_fs_root() !string {
	dir := os.join_path(os.temp_dir(),
		'v_io_fs_os_fs_test_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(dir)!
	return dir
}

fn test_os_fs_compile_time_interface_conformance() {
	assert_os_fs_interfaces[&OsFS]()
	assert_os_file_interfaces[OsFile]()
	assert_file_info_interfaces[OsFileInfo]()
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	filesystem := new_os_fs(dir)!
	as_fs := FS(filesystem)
	assert as_fs is ReadFileFS
	assert as_fs is ReadDirFS
	assert as_fs is StatFS
	assert as_fs is GlobFS
	assert as_fs is SubFS
	assert as_fs is WriteFileFS
	assert as_fs is CreateFS
	mut handle := filesystem.create('conformance.txt')!
	assert handle is File
	assert handle is ReadDirFile
	assert handle is io.Reader
	assert handle is io.Seeker
	assert handle is io.Closer
	handle.close()
}

fn test_os_fs_new_validates_root() {
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	file_path := os.join_path(dir, 'plain.txt')
	os.write_file(file_path, 'x')!
	if _ := new_os_fs(os.join_path(dir, 'missing')) {
		assert false
	}
	if _ := new_os_fs(file_path) {
		assert false
	}
	filesystem := new_os_fs(dir)!
	assert filesystem.stat('.')!.is_dir()
}

fn test_os_fs_invalid_paths_cannot_escape_root() {
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	filesystem := new_os_fs(dir)!
	filesystem.write_file('inside.txt', 'ok'.bytes())!
	mut bad_paths := ['', '/abs', 'a/', 'a//b', 'a/./b', 'a/../b', '..']
	$if windows {
		bad_paths << r'..\outside'
	}
	for bad in bad_paths {
		if _ := filesystem.open(bad) {
			assert false
		}
		if _ := filesystem.read_file(bad) {
			assert false
		}
		if _ := filesystem.read_dir(bad) {
			assert false
		}
		if _ := filesystem.stat(bad) {
			assert false
		}
		if _ := filesystem.glob(bad) {
			assert false
		}
		if _ := filesystem.sub(bad) {
			assert false
		}
		if _ := filesystem.write_file(bad, 'x'.bytes()) {
			assert false
		}
		if _ := filesystem.create(bad) {
			assert false
		}
	}
	assert read_file(filesystem, 'inside.txt')! == 'ok'.bytes()
}

fn test_os_fs_create_write_read_and_eof() {
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	filesystem := new_os_fs(dir)!
	mut created := create(filesystem, 'notes/deep/data.txt')!
	created.close()
	assert read_file(filesystem, 'notes/deep/data.txt')! == []u8{}
	assert stat(filesystem, 'notes/deep')!.is_dir()
	// Binary-safe replacement including NUL bytes.
	data := 'a\0b'.bytes()
	write_file(filesystem, 'notes/deep/data.txt', data)!
	assert read_file(filesystem, 'notes/deep/data.txt')! == data

	mut file := filesystem.open('notes/deep/data.txt')!
	mut reader := file as io.Reader
	mut buf := []u8{len: 16}
	n := reader.read(mut buf)!
	assert buf[..n] == data
	if _ := reader.read(mut buf) {
		assert false
	} else {
		assert err is io.Eof
	}
	info := file.stat()!
	assert info.name() == 'data.txt'
	assert info.size() == 3
	assert !info.is_dir()
	assert info.mod_time() > 0
	mut seeker := file as io.Seeker
	seeker.seek(1, .start)!
	mut n2 := reader.read(mut buf)!
	assert buf[..n2] == [u8(0), `b`]
	file.close()

	filesystem.write_file('notes/second.txt', 'second'.bytes())!
	assert filesystem.read_file('notes/second.txt')!.bytestr() == 'second'
	if _ := filesystem.read_file('notes/deep') {
		assert false
	}
	if _ := filesystem.write_file('notes/deep', 'x'.bytes()) {
		assert false
	}
	if _ := filesystem.create('notes/deep') {
		assert false
	}
	if _ := filesystem.open('missing.txt') {
		assert false
	}
}

fn test_os_fs_read_dir_and_stat() {
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	filesystem := new_os_fs(dir)!
	filesystem.write_file('docs/b.txt', 'bb'.bytes())!
	filesystem.write_file('docs/a.txt', 'a'.bytes())!
	os.mkdir_all(os.join_path(dir, 'docs', 'empty'))!

	assert os_fs_entry_names(read_dir(filesystem, '.')!) == ['docs']
	entries := filesystem.read_dir('docs')!
	assert os_fs_entry_names(entries) == ['a.txt', 'b.txt', 'empty']
	assert !entries[0].is_dir()
	assert entries[0].typ() == .regular
	assert entries[0].info()!.name() == 'a.txt'
	assert entries[0].info()!.size() == 1
	assert !entries[1].is_dir()
	assert entries[2].is_dir()
	assert entries[2].typ() == .directory
	assert entries[2].info()!.name() == 'empty'

	mut dir_file := filesystem.open('docs')!
	mut dir_reader := dir_file as ReadDirFile
	assert os_fs_entry_names(dir_reader.read_dir(2)!) == ['a.txt', 'b.txt']
	assert os_fs_entry_names(dir_reader.read_dir(-1)!) == ['empty']
	assert dir_reader.read_dir(1)!.len == 0
	assert dir_file.stat()!.is_dir()
	mut bytes := []u8{len: 4}
	if _ := dir_file.read(mut bytes) {
		assert false
	}
	dir_file.close()

	dir_info := stat(filesystem, 'docs')!
	assert dir_info.name() == 'docs'
	assert dir_info.is_dir()
	assert dir_info.mode().typ == .directory
	assert dir_info.mod_time() > 0
	if _ := filesystem.read_dir('docs/a.txt') {
		assert false
	}
}

fn test_os_fs_glob() {
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	filesystem := new_os_fs(dir)!
	filesystem.write_file('a.txt', 'a'.bytes())!
	filesystem.write_file('b.txt', 'b'.bytes())!
	filesystem.write_file('sub/c.txt', 'c'.bytes())!
	filesystem.write_file('sub/deep/d.log', 'd'.bytes())!
	os.mkdir_all(os.join_path(dir, 'empty'))!
	assert glob(filesystem, '*.txt')! == ['a.txt', 'b.txt']
	assert glob(filesystem, '[ab].txt')! == ['a.txt', 'b.txt']
	assert glob(filesystem, '?.txt')! == ['a.txt', 'b.txt']
	assert glob(filesystem, 'sub/*/*.log')! == ['sub/deep/d.log']
	assert glob(filesystem, '**/*.txt')! == ['sub/c.txt']
	assert glob(filesystem, '*/*.txt')! == ['sub/c.txt']
	assert glob(filesystem, 'a.txt')! == ['a.txt']
	assert glob(filesystem, 'empty')! == ['empty']
	assert glob(filesystem, 'missing*')! == []string{}
	assert glob(filesystem, 'missing/*.txt')! == []string{}
	if _ := glob(filesystem, '[bad') {
		assert false
	}
	if _ := filesystem.glob('a/../b') {
		assert false
	}
}

fn test_os_fs_sub() {
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	filesystem := new_os_fs(dir)!
	filesystem.write_file('sub/a.txt', 'one'.bytes())!
	filesystem.write_file('sub/nested/b.txt', 'two'.bytes())!
	subbed := sub(filesystem, 'sub')!
	assert subbed is OsFS
	assert os_fs_entry_names(read_dir(subbed, '.')!) == ['a.txt', 'nested']
	assert read_file(subbed, 'a.txt')! == 'one'.bytes()
	assert read_file(subbed, 'nested/b.txt')! == 'two'.bytes()
	assert stat(subbed, 'a.txt')!.name() == 'a.txt'
	assert glob(subbed, '*.txt')! == ['a.txt']
	assert glob(subbed, '*/*.txt')! == ['nested/b.txt']
	write_file(subbed, 'fresh.txt', 'three'.bytes())!
	assert read_file(filesystem, 'sub/fresh.txt')! == 'three'.bytes()
	mut handle := create(subbed, 'nested/c.txt')!
	handle.close()
	write_file(subbed, 'nested/c.txt', 'four'.bytes())!
	assert read_file(filesystem, 'sub/nested/c.txt')! == 'four'.bytes()
	deeper := sub(subbed, 'nested')!
	assert read_file(deeper, 'c.txt')! == 'four'.bytes()
	assert sub(filesystem, '.')! is OsFS
	if _ := sub(filesystem, 'missing') {
		assert false
	}
	if _ := sub(filesystem, '../sub') {
		assert false
	}
}

fn test_os_fs_walk_dir() {
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	filesystem := new_os_fs(dir)!
	filesystem.write_file('b/inner/x.txt', 'x'.bytes())!
	filesystem.write_file('a.txt', 'a'.bytes())!
	filesystem.write_file('b/deep.txt', 'd'.bytes())!
	mut collector := OsFSWalkCollector{}
	walk_dir(filesystem, '.', collector.cb)!
	assert collector.visits == ['.', 'a.txt', 'b', 'b/deep.txt', 'b/inner', 'b/inner/x.txt']
}

fn test_os_fs_create_handle_writes_through_unified_io() {
	dir := new_test_os_fs_root()!
	defer {
		os.rmdir_all(dir) or {}
	}
	filesystem := new_os_fs(dir)!
	mut handle := create(filesystem, 'stream.bin')!
	mut writer := handle as io.Writer
	io.write_all(mut writer, 'abc'.bytes())!
	mut str_writer := handle as io.StringWriter
	assert str_writer.write_string('def')! == 3
	mut flusher := handle as io.Flusher
	flusher.flush()!
	handle.close()
	assert read_file(filesystem, 'stream.bin')! == 'abcdef'.bytes()
}
