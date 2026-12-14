module verify

import os
import rand
import runtime

fn windows_cache_test_directory(parent string) !string {
	directory := os.join_path(parent, 'v_verify_cache_test_${rand.uuid_v4()}')
	os.mkdir_all(directory)!
	return directory
}

fn test_windows_replace_proof_file_never_copies_across_volumes() ! {
	destination_directory := windows_cache_test_directory(os.temp_dir())!
	defer { os.rmdir_all(destination_directory) or {} }
	// A copy across volumes could leave a partly written proof; the move must fail instead.
	mut source_parent := ''
	for candidate in [os.cache_dir(), os.home_dir()] {
		if candidate.len > 1 && candidate[..2].to_lower() != destination_directory[..2].to_lower() {
			source_parent = candidate
			break
		}
	}
	if source_parent == '' {
		eprintln('skipped: no writable folder on a second volume')
		return
	}
	source_directory := windows_cache_test_directory(source_parent)!
	defer { os.rmdir_all(source_directory) or {} }
	source := os.join_path(source_directory, 'record.tmp')
	destination := os.join_path(destination_directory, 'record.proof')
	os.write_file(source, 'record')!
	windows_replace_proof_file(source, destination) or {
		// ERROR_NOT_SAME_DEVICE
		assert err.code() == 17, err.msg()
		assert os.exists(source)
		assert !os.exists(destination)
		return
	}
	assert false, 'the move copied the file to another volume'
}

fn test_windows_replace_proof_file_releases_its_path_buffers() ! {
	// Under Boehm `free` does nothing, so only a `-gc none` build (as `v.exe` is built) can
	// tell a released buffer from a leaked one.
	$if gcboehm ? {
		return
	}
	directory := windows_cache_test_directory(os.temp_dir())!
	defer { os.rmdir_all(directory) or {} }
	first := os.join_path(directory, 'first')
	second := os.join_path(directory, 'second')
	os.write_file(first, 'record')!
	calls := 5000
	mut growth := i64(0)
	// The first round warms the allocator up; the second is measured.
	for _ in 0 .. 2 {
		before := runtime.used_memory()!
		for i in 0 .. calls {
			if i % 2 == 0 {
				windows_replace_proof_file(first, second)!
			} else {
				windows_replace_proof_file(second, first)!
			}
		}
		growth = i64(runtime.used_memory()!) - i64(before)
	}
	// Two UTF-16 copies of each path are allocated per call; leaking them adds at least this.
	wide_paths := i64(calls) * (first.len * 2 + 2 + second.len * 2 + 2)
	assert growth < wide_paths, 'growth ${growth} bytes is not below ${wide_paths}'
}
