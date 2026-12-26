module embed_file

import io
import io.fs
import os

fn data_path(name string) string {
	return @DIR + '/tests/' + name
}

// A const with nested structs and an EmbedFileData proves the shape `$embed_dir`
// generates can live in a constant.
const const_embedded_fs = EmbeddedFS{
	root:  'tests'
	files: [
		EmbeddedFile{
			name: 'a.txt'
			file: $embed_file('tests/a.txt')
		},
	]
}

fn sample_fs() EmbeddedFS {
	return EmbeddedFS{
		root:  'tests'
		files: [
			EmbeddedFile{
				name: 'a.txt'
				file: $embed_file('tests/a.txt')
			},
			EmbeddedFile{
				name: 'sub/b.txt'
				file: $embed_file('tests/v.png')
			},
		]
	}
}

fn test_const_embedded_fs() {
	assert fs.read_file(const_embedded_fs, 'a.txt')! == os.read_bytes(data_path('a.txt'))!
}

fn test_embedded_fs_read_dir_and_stat() {
	ef := sample_fs()
	entries := fs.read_dir(ef, '.')!
	assert entries.map(it.name()) == ['a.txt', 'sub']
	assert !entries[0].is_dir()
	assert entries[1].is_dir()
	sub_entries := fs.read_dir(ef, 'sub')!
	assert sub_entries.map(it.name()) == ['b.txt']
	assert fs.stat(ef, 'sub')!.is_dir()
	assert fs.stat(ef, 'a.txt')!.size() == u64(os.read_bytes(data_path('a.txt'))!.len)
}

fn test_embedded_file_handle_reads_and_seeks() {
	ef := sample_fs()
	expected := os.read_bytes(data_path('a.txt'))!
	mut file := ef.open_file('a.txt')!
	info := file.stat()!
	assert !info.is_dir()
	mut buf := []u8{len: 2}
	assert file.read(mut buf)! == 2
	assert buf.bytestr() == expected[..2].bytestr()
	file.seek(0, .start)!
	assert file.read(mut buf)! == 2
	assert buf.bytestr() == expected[..2].bytestr()
	file.seek(-1, .end)!
	mut last := []u8{len: 1}
	assert file.read(mut last)! == 1
	assert last.bytestr() == expected[expected.len - 1..].bytestr()
	if _ := file.read(mut last) {
		assert false
	} else {
		assert err is io.Eof
	}
	file.close()
}

fn test_content_hash_is_only_known_when_embedded() {
	ef := sample_fs()
	// A development build reads the files from disk, so no compile time hash exists.
	assert ef.content_hash('a.txt') == none
	assert ef.content_hash('missing') == none
}

fn test_live_without_a_source_root_is_the_static_tree() {
	// sample_fs has no aroot, like a production build: live() is a no-op.
	ef := sample_fs()
	live := ef.live()
	assert fs.read_file(live, 'a.txt')! == os.read_bytes(data_path('a.txt'))!
}

fn test_live_view_rescans_a_source_directory() {
	root := os.join_path(os.vtmp_dir(), 'embed_live_unit_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'a.txt'), 'a')!
	ef := EmbeddedFS{
		root:  'live'
		aroot: root
		files: []
		rules: [EmbedRule{
			prefix:  '.'
			pattern: '**/*.txt'
		}]
	}
	live := ef.live()
	assert fs.read_dir(live, '.')!.map(it.name()) == ['a.txt']
	os.write_file(os.join_path(root, 'b.txt'), 'b')!
	os.write_file(os.join_path(root, 'c.md'), 'c')!
	assert fs.read_dir(live, '.')!.map(it.name()) == ['a.txt', 'b.txt']
	assert fs.read_file(live, 'b.txt')! == 'b'.bytes()
	os.rm(os.join_path(root, 'a.txt'))!
	assert fs.read_dir(live, '.')!.map(it.name()) == ['b.txt']
}

fn test_embedded_fs_sub() {
	ef := sample_fs()
	subbed := fs.sub(ef, 'sub')!
	assert fs.read_file(subbed, 'b.txt')! == os.read_bytes(data_path('v.png'))!
	if _ := fs.sub(ef, 'a.txt') {
		assert false
	}
}

struct Walked {
mut:
	paths []string
}

fn test_embedded_fs_walk() {
	ef := sample_fs()
	mut walked := &Walked{}
	fs.walk_dir(ef, '.', fn [mut walked] (cpath string, _ os.WalkDirEntry) os.WalkDirAction {
		walked.paths << cpath
		return .proceed
	})!
	assert walked.paths == ['.', 'a.txt', 'sub', 'sub/b.txt']
}

fn test_embedded_fs_rejects_invalid_paths() {
	ef := sample_fs()
	if _ := ef.open('../a.txt') {
		assert false
	}
	if _ := fs.read_dir(ef, 'a.txt') {
		assert false
	}
	if _ := ef.open('missing') {
		assert false
	}
}

fn test_embedded_fs_glob() {
	ef := sample_fs()
	assert fs.glob(ef, '*')! == ['a.txt', 'sub']
	assert fs.glob(ef, '*.txt')! == ['a.txt']
	assert fs.glob(ef, 'sub/*')! == ['sub/b.txt']
	assert fs.glob(ef, 'missing/*')! == []string{}
	if _ := fs.glob(ef, '../*') {
		assert false
	}
}

fn test_embedded_file_handle_read_at() {
	ef := sample_fs()
	expected := os.read_bytes(data_path('a.txt'))!
	mut file := ef.open_file('a.txt')!
	mut buf := []u8{len: 2}
	assert file.read_at(mut buf, 0)! == 2
	assert buf.bytestr() == expected[..2].bytestr()
	// read_at does not move the read position.
	mut first := []u8{len: 1}
	assert file.read(mut first)! == 1
	assert first.bytestr() == expected[..1].bytestr()
	mut at_end := []u8{len: 1}
	if _ := file.read_at(mut at_end, i64(expected.len)) {
		assert false
	} else {
		assert err is io.Eof
	}
}

fn test_read_file_range() {
	ef := sample_fs()
	expected := os.read_bytes(data_path('a.txt'))!
	assert fs.read_file_range(ef, 'a.txt', 0, expected.len)!.bytestr() == expected.bytestr()
	if expected.len > 1 {
		part := fs.read_file_range(ef, 'a.txt', 1, expected.len - 1)!
		assert part.bytestr() == expected[1..].bytestr()
	}
}
