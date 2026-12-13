import os

fn test_truncate_preserves_existing_contents() ! {
	dir := os.join_path(os.vtmp_dir(), 'truncate_preserves_contents')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'data')
	for size in [0, 5, 11, 16] {
		os.write_file(path, 'hello world')!
		os.truncate(path, u64(size))!
		contents := os.read_bytes(path)!
		assert contents.len == size
		preserved := if size < 11 { size } else { 11 }
		assert contents[..preserved] == 'hello world'.bytes()[..preserved]
		if size > 11 {
			assert contents[11..] == []u8{len: size - 11}
		}
	}
}

fn test_truncate_missing_file_returns_error() ! {
	dir := os.join_path(os.vtmp_dir(), 'truncate_missing_file')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'missing')
	if _ := os.truncate(path, 5) {
		assert false, 'truncating a nonexistent file must fail'
	}
	assert !os.exists(path)
}
