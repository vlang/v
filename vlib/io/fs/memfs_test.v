module fs

import io
import os
import path

struct MemfsCase {
	name    string
	content string
}

fn memfs_test_names(entries []DirEntry) []string {
	mut names := []string{cap: entries.len}
	for entry in entries {
		names << entry.name()
	}
	return names
}

fn test_memfs_write_read_and_stat() {
	cases := [
		MemfsCase{
			name:    'a.txt'
			content: 'alpha'
		},
		MemfsCase{
			name:    'docs/b.txt'
			content: 'beta'
		},
		MemfsCase{
			name:    'docs/deep/c.txt'
			content: 'gamma'
		},
	]
	mut mem := memfs()
	for c in cases {
		mem.mkdir_all(path.dir(c.name), os.FileMode{})!
		mem.write_file(c.name, c.content.bytes())!
	}
	for c in cases {
		assert read_file(mem, c.name)! == c.content.bytes()
		info := stat(mem, c.name)!
		assert !info.is_dir()
		assert info.size() == u64(c.content.len)
		assert info.name() == path.base(c.name)
		assert info.mode().typ == .regular
	}
	dir_info := stat(mem, 'docs')!
	assert dir_info.is_dir()
	assert dir_info.mode().typ == .directory
	if _ := read_file(mem, 'docs/missing.txt') {
		assert false
	}
	if _ := read_file(mem, '../escape.txt') {
		assert false
	}
	if _ := stat(mem, 'docs/missing.txt') {
		assert false
	}
}

fn test_memfs_read_dir_sorted() {
	mut mem := memfs()
	mem.write_file('z.txt', 'z'.bytes())!
	mem.write_file('a.txt', 'a'.bytes())!
	mem.mkdir_all('m', os.FileMode{})!
	assert memfs_test_names(read_dir(mem, '.')!) == ['a.txt', 'm', 'z.txt']
	assert memfs_test_names(read_dir(mem, 'm')!) == []string{}
}

fn test_memfs_file_handle() {
	mut mem := memfs()
	mem.write_file('data.txt', 'abcdef'.bytes())!
	mut file := mem.open('data.txt')!
	mut buf := []u8{len: 4}
	n := file.read(mut buf)!
	assert n == 4
	assert buf.bytestr() == 'abcd'
	file.close()
	if _ := file.read(mut buf) {
		assert false
	}
}

fn test_memfs_create_and_write() {
	mut mem := memfs()
	mut file := mem.create('created.txt')!
	mut written := false
	if mut file is io.Writer {
		n := file.write('content'.bytes())!
		assert n == 7
		written = true
	}
	file.close()
	assert written
	assert read_file(mem, 'created.txt')! == 'content'.bytes()
}

fn test_memfs_rename_and_remove() {
	mut mem := memfs()
	mem.mkdir_all('tree/sub', os.FileMode{})!
	mem.write_file('tree/sub/leaf.txt', 'leaf'.bytes())!
	mem.rename('tree', 'moved')!
	assert read_file(mem, 'moved/sub/leaf.txt')! == 'leaf'.bytes()
	if _ := read_file(mem, 'tree/sub/leaf.txt') {
		assert false
	}
	mem.write_file('single.txt', 'x'.bytes())!
	mem.rename('single.txt', 'renamed.txt')!
	if _ := read_file(mem, 'single.txt') {
		assert false
	}
	assert read_file(mem, 'renamed.txt')! == 'x'.bytes()
	mem.rename('renamed.txt', 'moved') or { assert err.msg() != '' }
	mem.remove('renamed.txt')!
	if _ := read_file(mem, 'renamed.txt') {
		assert false
	}
	mem.remove('moved') or { assert err.msg() != '' }
	mem.remove_all('moved')!
	if _ := read_file(mem, 'moved/sub/leaf.txt') {
		assert false
	}
	mem.remove_all('missing')!
	mem.write_file('no/such/dir/file.txt', 'x'.bytes()) or { assert err.msg() != '' }
}

fn test_memfs_sub_shares_files() {
	mut mem := memfs()
	mem.mkdir_all('sub/deep', os.FileMode{})!
	mem.write_file('sub/deep/x.txt', 'x'.bytes())!
	subbed := mem.sub('sub')!
	assert read_file(subbed, 'deep/x.txt')! == 'x'.bytes()
	mem.write_file('sub/new.txt', 'new'.bytes())!
	assert read_file(subbed, 'new.txt')! == 'new'.bytes()
	assert memfs_test_names(read_dir(subbed, '.')!) == ['deep', 'new.txt']
	if _ := mem.sub('../bad') {
		assert false
	}
}

fn memfs_write_thread(mem MemFS, id int) {
	mut m := mem
	m.write_file('thread_${id}.txt', 'content ${id}'.bytes()) or { panic(err.msg()) }
}

fn memfs_read_thread(mem MemFS, name string) []u8 {
	mut file := mem.open(name) or { panic(err.msg()) }
	defer {
		file.close()
	}
	mut buf := []u8{len: 64}
	mut data := []u8{}
	for {
		n := file.read(mut buf) or {
			if err is io.Eof {
				break
			}
			panic(err.msg())
		}
		if n == 0 {
			break
		}
		data << buf[..n]
	}
	return data
}

fn test_memfs_concurrent_writes() {
	mut mem := memfs()
	writer_count := 8
	mut writers := []thread{cap: writer_count}
	for id in 0 .. writer_count {
		writers << spawn memfs_write_thread(mem, id)
	}
	writers.wait()
	for id in 0 .. writer_count {
		assert read_file(mem, 'thread_${id}.txt')! == 'content ${id}'.bytes()
	}
}

fn test_memfs_concurrent_reads_of_one_file() {
	mut mem := memfs()
	content := 'shared content'
	mem.write_file('shared.txt', content.bytes())!
	reader_count := 8
	mut readers := []thread []u8{cap: reader_count}
	for _ in 0 .. reader_count {
		readers << spawn memfs_read_thread(mem, 'shared.txt')
	}
	results := readers.wait()
	assert results.len == reader_count
	for result in results {
		assert result == content.bytes()
	}
}
