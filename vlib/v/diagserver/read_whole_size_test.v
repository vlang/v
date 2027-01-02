module diagserver

import os

fn test_read_whole_rejects_oversized_watched_file() {
	$if linux || macos ? {
		path := os.join_path(os.vtmp_dir(), 'v_diagserver_huge_${os.getpid()}.bin')
		os.rm(path) or {}
		defer {
			os.rm(path) or {}
		}
		os.write_file(path, '')!
		// A sparse file larger than max_watched_file_size must not be truncated
		// into an int or trigger a huge allocation.
		os.truncate(path, max_watched_file_size + 4096)!
		mut buffer := []u8{}
		assert read_whole(path, mut buffer) == none
		assert buffer.len == 0
	}
}
