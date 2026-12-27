module fstest

import io.fs
import os

fn test_check_fs_accepts_memfs() {
	mut mem := fs.memfs()
	mem.write_file('a.txt', 'a'.bytes())!
	mem.mkdir_all('sub', os.FileMode{})!
	mem.write_file('sub/b.txt', 'bb'.bytes())!
	check_fs(mem, [
		file('a.txt', 'a'),
		dir('sub'),
		file('sub/b.txt', 'bb'),
	])!
}

fn test_check_fs_reports_a_wrong_size() {
	mut mem := fs.memfs()
	mem.write_file('a.txt', 'a'.bytes())!
	if _ := check_fs(mem, [file('a.txt', 'different')]) {
		assert false, 'a size mismatch must be reported'
	}
}

fn test_check_fs_reports_a_missing_directory_entry() {
	mut mem := fs.memfs()
	mem.mkdir_all('sub', os.FileMode{})!
	mem.write_file('sub/b.txt', 'bb'.bytes())!
	if _ := check_fs(mem, [dir('sub')]) {
		assert false, 'a missing child must be reported'
	}
}

fn test_check_fs_walk_uses_directory_order() {
	mut mem := fs.memfs()
	mem.mkdir_all('a', os.FileMode{})!
	mem.write_file('a/b', 'child'.bytes())!
	mem.write_file('a-b', 'sibling'.bytes())!
	mem.write_file('!first', 'first'.bytes())!
	check_fs(mem, [
		file('a-b', 'sibling'),
		file('a/b', 'child'),
		dir('a'),
		file('!first', 'first'),
	])!
}

fn test_check_fs_with_explicit_root() {
	check_fs(fs.memfs(), [dir('.')])!
}
