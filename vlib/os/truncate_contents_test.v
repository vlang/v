import os

fn test_truncate_preserves_contents_and_zero_fills_extension() ! {
	dir := os.join_path(os.vtmp_dir(), 'truncate_contents_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'contents.txt')
	os.write_file(path, 'hello world')!

	os.truncate(path, 11)!
	assert os.read_file(path)! == 'hello world'

	os.truncate(path, 5)!
	assert os.read_file(path)! == 'hello'

	os.truncate(path, 8)!
	assert os.read_bytes(path)! == [u8(`h`), `e`, `l`, `l`, `o`, 0, 0, 0]

	os.truncate(path, 0)!
	assert os.file_size(path) == 0
	assert os.read_bytes(path)!.len == 0
}

fn test_truncate_missing_file_returns_error_without_creating_it() ! {
	dir := os.join_path(os.vtmp_dir(), 'truncate_missing_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'missing.txt')
	os.truncate(path, 5) or {
		assert !os.exists(path)
		return
	}
	assert false, 'truncate of a missing file must fail'
}
