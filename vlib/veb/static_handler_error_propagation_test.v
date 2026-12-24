module veb

import os

fn test_handle_static_propagates_ls_error() {
	// An existing regular file passes os.exists but os.ls must fail on it.
	file_path := os.join_path(os.vtmp_dir(), 'veb_static_ls_error_${os.getpid()}.txt')
	os.write_file(file_path, 'not a directory')!
	defer {
		os.rm(file_path) or {}
	}
	mut sh := StaticHandler{}
	sh.handle_static(file_path, false) or {
		assert err.msg().contains('ls()'), err.msg()
		return
	}
	assert false, 'handle_static should return an error when os.ls fails'
}
