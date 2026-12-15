// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

fn test_create_temp_file() {
	dir := join_path(temp_dir(), 'v_temp_file_test_${getpid()}')
	mkdir_all(dir)!
	defer {
		rmdir_all(dir) or {}
	}
	mut seen := map[string]bool{}
	mut paths := []string{}
	for i in 0 .. 8 {
		path, file := create_temp_file(dir)!
		mut f := file
		assert f.is_opened
		assert exists(path)
		assert !seen[path]
		seen[path] = true
		paths << path
		expected := 'content ${i}'
		f.write_string(expected)!
		f.seek(0, .start)!
		mut bytes := []u8{len: expected.len}
		assert f.read(mut bytes)! == expected.len
		assert bytes.bytestr() == expected
		f.close()
	}
	for i, path in paths {
		assert read_file(path)! == 'content ${i}'
		$if !windows {
			s := stat(path)!
			assert s.mode & 0o777 == 0o600
		}
	}
	// The default directory is temp_dir().
	path, file := create_temp_file('')!
	assert path.starts_with(temp_dir())
	mut f := file
	f.close()
	rm(path)!
}

fn test_create_temp_file_rejects_missing_dir() {
	dir := join_path(temp_dir(), 'v_temp_file_missing_${getpid()}')
	if path, f := create_temp_file(dir) {
		assert false, 'created ${path} (fd ${f.fd}) in a missing directory'
	} else {
		assert err.msg().contains('is not a directory')
	}
}
