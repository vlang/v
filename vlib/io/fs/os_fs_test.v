module fs

import io
import os

struct DirWalked {
mut:
	paths []string
}

fn test_dir_fs_reads_lists_and_walks() {
	root := os.join_path(os.vtmp_dir(), 'fs_dir_test_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'sub'))!
	os.write_file(os.join_path(root, 'a.txt'), 'a')!
	os.write_file(os.join_path(root, 'sub', 'b.txt'), 'bb')!

	filesystem := dir(root)
	assert read_file(filesystem, 'a.txt')! == 'a'.bytes()
	assert stat(filesystem, 'sub')!.is_dir()
	assert read_dir(filesystem, '.')!.map(it.name()) == ['a.txt', 'sub']
	assert read_file(sub(filesystem, 'sub')!, 'b.txt')! == 'bb'.bytes()

	mut walked := &DirWalked{}
	walk_dir(filesystem, '.', fn [mut walked] (cpath string, _ os.WalkDirEntry) os.WalkDirAction {
		walked.paths << cpath
		return .proceed
	})!
	assert walked.paths == ['.', 'a.txt', 'sub', 'sub/b.txt']
}

fn test_dir_fs_rejects_escape() {
	root := os.join_path(os.vtmp_dir(), 'fs_dir_escape_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	filesystem := dir(root)
	if _ := filesystem.open('../x') {
		assert false
	}
	if _ := read_file(filesystem, 'missing.txt') {
		assert false
	}
}

fn test_dir_file_reads_successive_pages_per_handle() {
	root := os.join_path(os.vtmp_dir(), 'fs_dir_pages_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	for name in ['c', 'b', 'a'] {
		os.write_file(os.join_path(root, name), name)!
	}
	filesystem := dir(root)
	mut file := filesystem.open('.')!
	defer {
		file.close()
	}
	if mut file is ReadDirFile {
		assert file.read_dir(1)!.map(it.name()) == ['a']
		assert file.read_dir(1)!.map(it.name()) == ['b']
		assert file.read_dir(0)!.map(it.name()) == ['c']
		assert file.read_dir(-1)!.len == 0
		if _ := file.read_dir(1) {
			assert false, 'expected EOF after the last page'
		} else {
			assert err is io.Eof
		}
	} else {
		assert false, 'expected a directory reader'
	}
	mut again := filesystem.open('.')!
	defer {
		again.close()
	}
	if mut again is ReadDirFile {
		assert again.read_dir(10)!.map(it.name()) == ['a', 'b', 'c']
	} else {
		assert false, 'expected a directory reader'
	}
}
