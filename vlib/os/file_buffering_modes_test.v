// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

const buffering_root = join_path_single(vtmp_dir(), 'os_buffering_${getpid()}')

fn testsuite_begin() {
	rmdir_all(buffering_root) or {}
	mkdir_all(buffering_root)!
}

fn testsuite_end() {
	rmdir_all(buffering_root) or {}
}

fn test_set_line_buffered_keeps_all_written_data() {
	path := join_path(buffering_root, 'line.txt')
	mut f := create(path)!
	f.set_line_buffered()
	f.write_string('first\nsecond')!
	f.close()
	assert read_file(path)! == 'first\nsecond'
}

fn test_set_unbuffered_writes_reach_the_file_before_close() {
	path := join_path(buffering_root, 'none.txt')
	mut f := create(path)!
	defer {
		f.close()
	}
	f.set_unbuffered()
	f.write_string('visible')!
	// An unbuffered stream hands every byte to the OS right away, so another
	// reader sees it while the stream is still open.
	assert read_file(path)! == 'visible'
}
