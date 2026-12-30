// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

fn test_find_abs_path_of_executable_rejects_an_empty_name() {
	find_abs_path_of_executable('') or {
		assert err.msg() == 'expected non empty `exe_name`'
		return
	}
	assert false, 'an empty executable name must fail'
}

fn test_missing_executable_is_reported() {
	missing := 'v_os_no_such_executable_xyz'
	find_abs_path_of_executable(missing) or {
		assert err.msg() == 'os: failed to find executable'
		assert !exists_in_system_path(missing)
		return
	}
	assert false, 'a missing executable must fail'
}

fn test_exists_in_system_path_checks_that_the_file_exists() {
	missing_abs := join_path(temp_dir(), 'v_no_such_executable_xyz')
	assert !exists_in_system_path(missing_abs)
	assert !exists_in_system_path('.' + path_separator + 'v_no_such_executable_xyz')
}

fn test_find_abs_path_of_executable_searches_path() {
	known := $if windows { 'cmd.exe' } $else { 'sh' }
	found := find_abs_path_of_executable(known)!
	assert is_abs_path(found)
	assert is_executable(found)
	assert exists_in_system_path(known)
}

fn test_relative_executable_path_with_a_separator_is_resolved() {
	exe := executable()
	old_wd := getwd()
	chdir(dir(exe))!
	defer {
		chdir(old_wd) or {}
	}
	name := '.' + path_separator + file_name(exe)
	found := find_abs_path_of_executable(name)!
	assert is_abs_path(found)
	assert file_name(found) == file_name(exe)
	assert exists(found)
	// A relative name with a separator that does not exist is not found.
	find_abs_path_of_executable(name + '_missing') or {
		assert err.msg() == 'os: failed to find executable'
		return
	}
	assert false, 'a missing relative executable must fail'
}
