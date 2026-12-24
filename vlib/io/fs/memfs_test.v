module fs

import io
import os

// These generic helpers turn interface conformance into a compile-time check:
// an `$else` branch that calls an undefined function fails compilation if a
// type stops implementing one of the required interfaces.
fn assert_mem_fs_interfaces[T]() {
	$if T is FS {
	} $else {
		mem_fs_missing_fs[T]()
	}
	$if T is ReadFileFS {
	} $else {
		mem_fs_missing_read_file_fs[T]()
	}
	$if T is ReadDirFS {
	} $else {
		mem_fs_missing_read_dir_fs[T]()
	}
	$if T is StatFS {
	} $else {
		mem_fs_missing_stat_fs[T]()
	}
	$if T is GlobFS {
	} $else {
		mem_fs_missing_glob_fs[T]()
	}
	$if T is SubFS {
	} $else {
		mem_fs_missing_sub_fs[T]()
	}
	$if T is WriteFileFS {
	} $else {
		mem_fs_missing_write_file_fs[T]()
	}
	$if T is CreateFS {
	} $else {
		mem_fs_missing_create_fs[T]()
	}
}

fn assert_mem_file_interfaces[T]() {
	$if T is File {
	} $else {
		mem_file_missing_file[T]()
	}
	$if T is ReadDirFile {
	} $else {
		mem_file_missing_read_dir_file[T]()
	}
	$if T is io.ReaderWriter {
	} $else {
		mem_file_missing_reader_writer[T]()
	}
	$if T is io.Seeker {
	} $else {
		mem_file_missing_seeker[T]()
	}
	$if T is io.RandomReader {
	} $else {
		mem_file_missing_random_reader[T]()
	}
	$if T is io.RandomWriter {
	} $else {
		mem_file_missing_random_writer[T]()
	}
	$if T is io.Closer {
	} $else {
		mem_file_missing_closer[T]()
	}
	$if T is io.Peeker {
	} $else {
		mem_file_missing_peeker[T]()
	}
	$if T is io.Sized {
	} $else {
		mem_file_missing_sized[T]()
	}
	$if T is io.Flusher {
	} $else {
		mem_file_missing_flusher[T]()
	}
	$if T is io.ByteReader {
	} $else {
		mem_file_missing_byte_reader[T]()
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
	$if T is io.Seeker {
	} $else {
		os_file_missing_seeker[T]()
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

fn assert_dir_entry_interfaces[T]() {
	$if T is DirEntry {
	} $else {
		info_missing_dir_entry[T]()
	}
}

fn test_compile_time_interface_conformance() {
	assert_mem_fs_interfaces[&MemFS]()
	assert_mem_fs_interfaces[&MemSubFS]()
	assert_mem_file_interfaces[MemFile]()
	assert_os_file_interfaces[OsFile]()
	assert_file_info_interfaces[MemInfo]()
	assert_dir_entry_interfaces[MemDirEntry]()
	assert_file_info_interfaces[OsFileInfo]()

	m := new_mem_fs()
	mut file := m.create('a.txt')!
	file.close()
	assert file is File
	assert file is ReadDirFile
	assert file is io.ReaderWriter
	assert file is io.Seeker
	assert file is io.RandomReader
	assert file is io.RandomWriter
	assert file is io.Closer
	assert file is io.Peeker
	assert file is io.Sized
	assert file is io.Flusher
	assert file is io.ByteReader
}

fn test_mem_fs_create_write_read_and_close() {
	mut filesystem := new_mem_fs()
	mut handle := create(filesystem, 'hello.txt')!
	mut writer := handle as io.Writer
	assert writer.write('hello world'.bytes())! == 11
	mut seeker := handle as io.Seeker
	seeker.seek(0, .start)!
	mut peeked := handle as io.Peeker
	assert peeked.peek(5)! == 'hello'.bytes()
	mut reader := handle as io.Reader
	mut buf := []u8{len: 32}
	n := reader.read(mut buf)!
	assert buf[..n].bytestr() == 'hello world'
	if _ := reader.read(mut buf) {
		assert false
	} else {
		assert err is io.Eof
	}
	handle.close()
	assert read_file(filesystem, 'hello.txt')! == 'hello world'.bytes()

	mut flush := handle as io.Flusher
	flush.flush()!
	mut closed_reader := handle as io.Reader
	if _ := closed_reader.read(mut buf) {
		assert false
	} else {
		assert err.msg().contains('closed')
	}
	mut closed_writer := handle as io.Writer
	if _ := closed_writer.write('x'.bytes()) {
		assert false
	} else {
		assert err.msg().contains('closed')
	}
	if _ := handle.stat() {
		assert false
	} else {
		assert err.msg().contains('closed')
	}
}

fn test_mem_fs_write_file_dispatch_and_helpers() {
	mut filesystem := new_mem_fs()
	write_file(filesystem, 'sub/deep/data.txt', 'abc'.bytes())!
	assert read_file(filesystem, 'sub/deep/data.txt')! == 'abc'.bytes()
	assert stat(filesystem, 'sub/deep')!.is_dir()
	// Atomic replacement: the old slice held by the caller stays unchanged.
	original := read_file(filesystem, 'sub/deep/data.txt')!
	write_file(filesystem, 'sub/deep/data.txt', 'longer value'.bytes())!
	assert original == 'abc'.bytes()
	assert read_file(filesystem, 'sub/deep/data.txt')! == 'longer value'.bytes()

	// Invalid names are rejected by both the helper and the backend.
	for bad in ['', '/abs', 'a/', 'a//b', 'a/./b', 'a/../b'] {
		if _ := write_file(filesystem, bad, 'x'.bytes()) {
			assert false
		}
		if _ := create(filesystem, bad) {
			assert false
		}
		if _ := filesystem.read_file(bad) {
			assert false
		}
		if _ := filesystem.stat(bad) {
			assert false
		}
		if _ := filesystem.read_dir(bad) {
			assert false
		}
		if _ := filesystem.glob(bad) {
			assert false
		}
	}
}

// CreateOnlyFS implements FS and CreateFS but not WriteFileFS, exercising the
// write_file helper's create-and-write fallback.
struct CreateOnlyFS {
	root &MemFS
}

fn (c CreateOnlyFS) open(name string) !File {
	return c.root.open(name)
}

fn (c CreateOnlyFS) create(name string) !File {
	return c.root.create(name)
}

// OpenOnlyFS implements only FS, so create and write_file must report errors.
struct OpenOnlyFS {
	root &MemFS
}

fn (o OpenOnlyFS) open(name string) !File {
	return o.root.open(name)
}

fn test_write_file_falls_back_to_create() {
	mut root := new_mem_fs()
	write_file(CreateOnlyFS{ root: root }, 'fallback.txt', 'written'.bytes())!
	assert read_file(root, 'fallback.txt')! == 'written'.bytes()
	if _ := create(OpenOnlyFS{ root: root }, 'nope.txt') {
		assert false
	} else {
		assert err.msg().contains('does not support create')
	}
	if _ := write_file(OpenOnlyFS{ root: root }, 'nope.txt', 'x'.bytes()) {
		assert false
	} else {
		assert err.msg().contains('does not support create')
	}
}

fn test_mem_fs_seek_and_sized() {
	mut filesystem := new_mem_fs()
	filesystem.write_file('seek.txt', '0123456789'.bytes())!
	mut file := filesystem.open('seek.txt')!
	mut seeker := file as io.Seeker
	mut seq := file as io.Reader
	mut sized := file as io.Sized
	mut byte_reader := file as io.ByteReader
	mut peeker := file as io.Peeker
	mut writer := file as io.Writer
	seeker.seek(3, .start)!
	mut buf := []u8{len: 4}
	assert seq.read(mut buf)! == 4
	assert buf.bytestr() == '3456'
	seeker.seek(-2, .current)!
	assert seq.read(mut buf)! == 4
	assert buf[..4].bytestr() == '5678'
	seeker.seek(-3, .end)!
	assert sized.len() == 3
	assert byte_reader.read_byte()! == `7`
	assert peeker.peek(10)! == '89'.bytes()
	assert sized.len() == 2
	seeker.seek(-100, .start) or {
		assert err.msg().contains('negative seek')
	}
	// Seeking past the end and writing zero-fills the gap.
	seeker.seek(13, .start)!
	assert sized.len() == 0
	assert seq.read(mut buf) or {
		assert err is io.Eof
		0
	} == 0
	writer.write('Z'.bytes())!
	assert read_file(filesystem, 'seek.txt')! == '0123456789\0\0\0Z'.bytes()
	assert stat(filesystem, 'seek.txt')!.size() == 14
	file.close()
}

fn test_mem_fs_random_access() {
	mut filesystem := new_mem_fs()
	filesystem.write_file('rand.txt', 'abcdef'.bytes())!
	mut file := filesystem.open('rand.txt')!
	mut reader := file as io.RandomReader
	mut writer := file as io.RandomWriter
	mut buf := []u8{len: 4}
	assert reader.read_from(2, mut buf)! == 4
	assert buf.bytestr() == 'cdef'
	assert reader.read_from(6, mut buf)! == 0
	assert reader.read_from(100, mut buf)! == 0
	// Sequential cursor was not moved by read_from.
	mut seq := file as io.Reader
	assert seq.read(mut buf)! == 4
	assert buf.bytestr() == 'abcd'
	assert writer.write_to(4, 'XY'.bytes())! == 2
	assert read_file(filesystem, 'rand.txt')! == 'abcdXY'.bytes()
	// Cursor stays at 4 after write_to.
	sized := file as io.Sized
	assert sized.len() == 2
	assert writer.write_to(9, '!'.bytes())! == 1
	assert read_file(filesystem, 'rand.txt')! == 'abcdXY\0\0\0!'.bytes()
	file.close()
}

fn test_mem_fs_directories_and_read_dir() {
	mut filesystem := new_mem_fs()
	filesystem.mkdir('docs')!
	filesystem.write_file('docs/b.txt', 'b'.bytes())!
	filesystem.write_file('docs/a.txt', 'a'.bytes())!
	filesystem.write_file('docs/sub/c.txt', 'c'.bytes())!
	assert mem_entry_names(read_dir(filesystem, '.')!) == ['docs']
	assert mem_entry_names(read_dir(filesystem, 'docs')!) == ['a.txt', 'b.txt', 'sub']
	assert mem_entry_names(read_dir(filesystem, 'docs/sub')!) == ['c.txt']

	mut dir := filesystem.open('docs')!
	mut dir_reader := dir as ReadDirFile
	assert mem_entry_names(dir_reader.read_dir(2)!) == ['a.txt', 'b.txt']
	assert mem_entry_names(dir_reader.read_dir(-1)!) == ['sub']
	assert dir_reader.read_dir(1)!.len == 0
	mut bytes := []u8{len: 4}
	if _ := dir.read(mut bytes) {
		assert false
	} else {
		assert err.msg().contains('is a directory')
	}
	dir.close()

	if _ := filesystem.write_file('docs', 'x'.bytes()) {
		assert false
	}
	if _ := filesystem.create('docs') {
		assert false
	}
	if _ := filesystem.mkdir('docs/a.txt') {
		assert false
	}
	if _ := filesystem.write_file('docs/a.txt/nested', 'x'.bytes()) {
		assert false
	}
	if _ := filesystem.open('missing.txt') {
		assert false
	}
	if _ := filesystem.read_dir('docs/a.txt') {
		assert false
	}
}

fn test_mem_fs_stat_and_entries() {
	mut filesystem := new_mem_fs()
	filesystem.write_file('dir/file.txt', 'hello'.bytes())!
	filesystem.mkdir('dir/empty')!
	info := stat(filesystem, 'dir/file.txt')!
	assert info.name() == 'file.txt'
	assert info.size() == 5
	assert !info.is_dir()
	assert info.mode().typ == .regular
	assert info.mode().owner.read && info.mode().owner.write
	assert info.mod_time() == 0
	dir_info := stat(filesystem, 'dir')!
	assert dir_info.name() == 'dir'
	assert dir_info.is_dir()
	assert dir_info.mode().typ == .directory
	assert dir_info.mode().owner.execute

	entries := read_dir(filesystem, 'dir')!
	assert entries.map(it.name()) == ['empty', 'file.txt']
	assert entries[0].is_dir()
	assert entries[0].typ() == .directory
	assert entries[0].info()!.name() == 'empty'
	assert !entries[1].is_dir()
	assert entries[1].typ() == .regular
	assert entries[1].info()!.size() == 5

	mut handle := filesystem.open('dir/file.txt')!
	file_info := handle.stat()!
	assert file_info.name() == 'file.txt'
	assert file_info.size() == 5
	handle.close()
}

fn test_mem_fs_glob() {
	mut filesystem := new_mem_fs()
	filesystem.write_file('a.txt', 'a'.bytes())!
	filesystem.write_file('b.txt', 'b'.bytes())!
	filesystem.write_file('sub/c.txt', 'c'.bytes())!
	filesystem.write_file('sub/deep/d.log', 'd'.bytes())!
	filesystem.mkdir('empty')!
	assert glob(filesystem, '*.txt')! == ['a.txt', 'b.txt']
	assert glob(filesystem, '[ab].txt')! == ['a.txt', 'b.txt']
	assert glob(filesystem, '?.txt')! == ['a.txt', 'b.txt']
	assert glob(filesystem, 'sub/*/*.log')! == ['sub/deep/d.log']
	assert glob(filesystem, '**/*.txt')! == ['sub/c.txt']
	assert glob(filesystem, '*/*.txt')! == ['sub/c.txt']
	assert glob(filesystem, 'a.txt')! == ['a.txt']
	assert glob(filesystem, 'empty')! == ['empty']
	assert glob(filesystem, 'missing*')! == []string{}
	if _ := glob(filesystem, '[bad') {
		assert false
	}
	if _ := filesystem.glob('a/../b') {
		assert false
	}
}

fn test_mem_fs_sub() {
	mut filesystem := new_mem_fs()
	filesystem.write_file('sub/a.txt', 'one'.bytes())!
	filesystem.write_file('sub/nested/b.txt', 'two'.bytes())!
	subbed := sub(filesystem, 'sub')!
	assert read_file(subbed, 'a.txt')! == 'one'.bytes()
	assert read_file(subbed, 'nested/b.txt')! == 'two'.bytes()
	assert mem_entry_names(read_dir(subbed, '.')!) == ['a.txt', 'nested']
	assert stat(subbed, 'a.txt')!.name() == 'a.txt'
	assert glob(subbed, '*.txt')! == ['a.txt']
	assert glob(subbed, '*/*.txt')! == ['nested/b.txt']
	write_file(subbed, 'fresh.txt', 'three'.bytes())!
	assert read_file(filesystem, 'sub/fresh.txt')! == 'three'.bytes()
	mut handle := create(subbed, 'nested/c.txt')!
	mut sub_writer := handle as io.Writer
	sub_writer.write('four'.bytes())!
	handle.close()
	assert read_file(filesystem, 'sub/nested/c.txt')! == 'four'.bytes()
	deeper := sub(subbed, 'nested')!
	assert read_file(deeper, 'c.txt')! == 'four'.bytes()
	if _ := sub(filesystem, 'missing') {
		assert false
	}
	if _ := sub(filesystem, '../sub') {
		assert false
	}
}

struct VisitCollector {
mut:
	visits []string
}

fn (mut c VisitCollector) cb(p string, _ os.WalkDirEntry) os.WalkDirAction {
	c.visits << p
	return .proceed
}

fn test_mem_fs_walk_dir() {
	mut filesystem := new_mem_fs()
	filesystem.write_file('b/inner/x.txt', 'x'.bytes())!
	filesystem.write_file('a.txt', 'a'.bytes())!
	filesystem.write_file('b/deep.txt', 'd'.bytes())!
	mut collector := VisitCollector{}
	walk_dir(filesystem, '.', collector.cb)!
	assert collector.visits == ['.', 'a.txt', 'b', 'b/deep.txt', 'b/inner', 'b/inner/x.txt']
}

fn test_mem_fs_shared_backing_and_copies() {
	mut filesystem := new_mem_fs()
	write_file(filesystem, 'shared.txt', 'start'.bytes())!
	mut first := filesystem.open('shared.txt')!
	mut second := filesystem.open('shared.txt')!
	mut first_writer := first as io.Writer
	mut first_seeker := first as io.Seeker
	mut second_reader := second as io.Reader
	first_seeker.seek(0, .end)!
	first_writer.write('!'.bytes())!
	mut buf := []u8{len: 16}
	n := second_reader.read(mut buf)!
	assert buf[..n].bytestr() == 'start!'
	snapshot := filesystem.read_file('shared.txt')!
	first_writer.write('?'.bytes())!
	assert snapshot == 'start!'.bytes()
	assert filesystem.read_file('shared.txt')! == 'start!?'.bytes()
	first.close()
	second.close()
}

fn test_os_file_adapter() {
	dir := os.join_path(os.temp_dir(), 'v_io_fs_os_file_test_${os.getpid()}')
	os.mkdir_all(dir)!
	file_path := os.join_path(dir, 'data.txt')
	defer {
		os.rm(file_path) or {}
		os.rmdir(dir) or {}
	}
	os.write_file(file_path, 'disk bytes')!

	mut adapted := os_file_from_path(file_path)!
	contents := io.read_all(
		reader:                adapted
		read_to_end_of_stream: true
	)!
	assert contents.bytestr() == 'disk bytes'
	info := adapted.stat()!
	assert info.name() == 'data.txt'
	assert info.size() == 10
	assert !info.is_dir()
	assert info.mod_time() > 0
	adapted.seek(5, .start)!
	mut buf := []u8{len: 8}
	n := adapted.read(mut buf)!
	assert buf[..n].bytestr() == 'bytes'
	adapted.close()

	mut dir_handle := os_file_from_path(dir)!
	entries := dir_handle.read_dir(-1)!
	assert mem_entry_names(entries) == ['data.txt']
	assert !entries[0].is_dir()
	assert entries[0].typ() == .regular
	assert entries[0].info()!.size() == 10
	dir_handle.close()

	raw := os.open_file(file_path, 'r')!
	mut bare := os_file(raw)
	mut bare_buf := []u8{len: 16}
	n2 := bare.read(mut bare_buf)!
	assert bare_buf[..n2].bytestr() == 'disk bytes'
	if _ := bare.stat() {
		assert false
	} else {
		assert err.msg().contains('no path')
	}
	bare.close()
}

fn mem_entry_names(entries []DirEntry) []string {
	mut names := []string{cap: entries.len}
	for entry in entries {
		names << entry.name()
	}
	return names
}
