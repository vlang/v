module driver

import os

const short_root = 'C:\\Users\\u\\AppData\\Local\\v3cc'

// dir_of_len returns a build directory path of exactly `len` bytes.
fn dir_of_len(len int) string {
	prefix := 'C:\\out\\'
	suffix := '\\.a.exe.v3cc.123'
	return prefix + 'x'.repeat(len - prefix.len - suffix.len) + suffix
}

fn test_short_build_dir_boundary_is_the_short_root_len() {
	below := dir_of_len(v3_cc_dir_short_root_len - 1)
	assert below.len == 239
	dir, moved := v3_short_build_dir_for(below, '', true, short_root)
	assert !moved
	assert dir == below
	at := dir_of_len(v3_cc_dir_short_root_len)
	assert at.len == 240
	moved_dir, moved_at := v3_short_build_dir_for(at, '', true, short_root)
	assert moved_at
	assert moved_dir.starts_with(short_root + '\\')
}

// test_short_build_dir_counts_the_output_name is a directory short enough to stay, with a
// DLL whose name (which the C compiler writes in it) makes the whole path too long for tcc.
fn test_short_build_dir_counts_the_output_name() {
	dir := dir_of_len(224)
	dll := 'l'.repeat(76) + '.dll'
	assert dll.len == 80
	kept_dir, kept := v3_short_build_dir_for(dir, 'out', true, short_root)
	assert !kept
	assert kept_dir == dir
	moved_dir, moved := v3_short_build_dir_for(dir, dll, true, short_root)
	assert moved
	assert moved_dir.starts_with(short_root + '\\')
	assert (moved_dir + '\\' + dll).len < v3_max_path
	// The longest output path that fits keeps the directory, one more moves it.
	fits := 'f'.repeat(v3_max_path - 1 - dir.len - 1)
	assert (dir + '\\' + fits).len == v3_max_path - 1
	_, fits_moved := v3_short_build_dir_for(dir, fits, true, short_root)
	assert !fits_moved
	_, over_moved := v3_short_build_dir_for(dir, fits + 'f', true, short_root)
	assert over_moved
	// Only Windows has the MAX_PATH limit.
	_, other_host := v3_short_build_dir_for(dir, dll, false, short_root)
	assert !other_host
}

// test_short_build_dir_stays_when_the_output_name_fits_nowhere is a DLL name too long for
// both the build directory and the short root (but not for its own folder): moving would not
// help, so the directory stays, and the C compiler writes the DLL's final path instead.
fn test_short_build_dir_stays_when_the_output_name_fits_nowhere() {
	dir := dir_of_len(224)
	short_len := short_root.len + 1 + 16
	assert short_len == 46
	dll := 'l'.repeat(216) + '.dll'
	assert dll.len == 220
	bin_file := 'C:\\out\\' + dll
	assert bin_file.len < v3_max_path
	kept_dir, moved := v3_short_build_dir_for(dir, dll, true, short_root)
	assert !moved
	assert kept_dir == dir
	assert v3_staged_output_for(kept_dir, dll, bin_file, true) == bin_file
	// The longest name that fits in the short root moves the directory, and is staged there.
	fits := 'f'.repeat(v3_max_path - 1 - short_len - 1)
	moved_dir, fits_moved := v3_short_build_dir_for(dir, fits, true, short_root)
	assert fits_moved
	assert (moved_dir + '\\' + fits).len == v3_max_path - 1
	assert v3_staged_output_for(moved_dir, fits, bin_file, true) == os.join_path_single(moved_dir,
		fits)
	_, over_moved := v3_short_build_dir_for(dir, fits + 'f', true, short_root)
	assert !over_moved
}

fn test_failed_link_does_not_truncate_an_existing_dll() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_dll_staging_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Use a short real filename and simulate a long build directory on every host.
	name := 'library.dll'
	output := os.join_path(root, name)
	dir := dir_of_len(v3_max_path - name.len)
	assert v3_staged_output_for(dir, name, output, true) == output
	os.write_file(output, 'previous DLL')!
	staged := v3_staged_output_for(dir, name, output, true)
	assert staged == os.join_path_single(dir, name)
	assert staged != output
	assert v3_compiler_output_too_long(staged, true, true)
	assert !v3_compiler_output_too_long(staged, false, true)
	assert os.read_file(output)! == 'previous DLL'
}

// test_staged_output_for_a_long_dir_that_moved is a directory too long for tcc, which moves
// whatever the output's name, with a DLL name that is still too long in the short root.
fn test_staged_output_for_a_long_dir_that_moved() {
	dir := dir_of_len(400)
	dll := 'l'.repeat(216) + '.dll'
	bin_file := 'C:\\out\\' + dll
	moved_dir, moved := v3_short_build_dir_for(dir, dll, true, short_root)
	assert moved
	assert moved_dir.starts_with(short_root + '\\')
	assert v3_staged_output_for(moved_dir, dll, bin_file, true) == bin_file
	// The usual names are always staged in the build directory.
	for name in ['out', 'out.exe', 'a.dll'] {
		assert v3_staged_output_for(moved_dir, name, bin_file, true) == os.join_path_single(moved_dir,
			name)
	}
	// Only Windows has the MAX_PATH limit.
	assert v3_staged_output_for(dir, dll, bin_file, false) == os.join_path_single(dir, dll)
}

// test_compiler_output_past_max_path_with_tcc is a DLL whose final path is itself past
// MAX_PATH, with a name that does not fit in the short root either: tcc, which is not
// long-path aware, cannot write it, while a long-path aware compiler can.
fn test_compiler_output_past_max_path_with_tcc() {
	dir := dir_of_len(224)
	dll := 'l'.repeat(216) + '.dll'
	bin_file := 'C:\\' + 'o'.repeat(97) + '\\' + dll
	assert bin_file.len == 321
	kept_dir, moved := v3_short_build_dir_for(dir, dll, true, short_root)
	assert !moved
	cc_out := v3_staged_output_for(kept_dir, dll, bin_file, true)
	assert cc_out == bin_file
	assert v3_compiler_output_too_long(cc_out, true, true)
	assert !v3_compiler_output_too_long(cc_out, false, true)
	assert !v3_compiler_output_too_long(cc_out, true, false)
	// The longest path that tcc can write is one shorter than MAX_PATH.
	assert !v3_compiler_output_too_long('C:\\' + 'p'.repeat(v3_max_path - 4), true, true)
	assert v3_compiler_output_too_long('C:\\' + 'p'.repeat(v3_max_path - 3), true, true)
	// A path staged in the build directory always fits.
	fits := 'f'.repeat(v3_max_path - 1 - (short_root.len + 1 + 16) - 1)
	moved_dir, _ := v3_short_build_dir_for(dir, fits, true, short_root)
	assert !v3_compiler_output_too_long(v3_staged_output_for(moved_dir, fits, bin_file, true),
		true, true)
}

fn test_short_build_dir_moves_a_long_dir_only_on_a_windows_host() {
	long := dir_of_len(400)
	moved_dir, moved := v3_short_build_dir_for(long, '', true, short_root)
	assert moved
	// The name is a digest, so it is short however long the output's name is, and it is
	// the same for the same directory.
	assert moved_dir.len == short_root.len + 1 + 16
	again, _ := v3_short_build_dir_for(long, '', true, short_root)
	assert again == moved_dir
	other, _ := v3_short_build_dir_for(dir_of_len(401), '', true, short_root)
	assert other != moved_dir
	// Only Windows has the MAX_PATH limit, so any other host keeps the directory.
	kept_dir, kept := v3_short_build_dir_for(long, '', false, short_root)
	assert !kept
	assert kept_dir == long
}

fn test_short_build_dir_stays_without_a_usable_root() {
	long := dir_of_len(400)
	for root in ['', 'C:\\' + 'r'.repeat(v3_cc_dir_short_root_len)] {
		dir, moved := v3_short_build_dir_for(long, '', true, root)
		assert !moved
		assert dir == long
	}
}

fn test_short_build_root_is_per_user() {
	$if windows {
		root := v3_short_build_root()
		assert root == os.getenv('LOCALAPPDATA').trim_right('\\/') + '\\v3cc'
		assert !root.to_lower().starts_with(os.getenv('SystemDrive').to_lower() + '\\v3cc')
	}
}

fn test_mkdir_all_shared_accepts_a_dir_that_already_exists() ! {
	dir := os.join_path(os.vtmp_dir(), 'v3_mkdir_all_shared_${os.getpid()}', 'nested')
	defer {
		os.rmdir_all(os.dir(dir)) or {}
	}
	v3_mkdir_all_shared(dir)!
	v3_mkdir_all_shared(dir)!
	assert os.is_dir(dir)
}

fn mkdir_all_shared_ok(dir string) bool {
	v3_mkdir_all_shared(dir) or { return false }
	return true
}

// test_mkdir_all_shared_survives_builds_creating_the_same_parent runs many creations at once
// under one parent that does not exist yet, the way parallel builds create the short root.
fn test_mkdir_all_shared_survives_builds_creating_the_same_parent() {
	base := os.join_path(os.vtmp_dir(), 'v3_mkdir_all_race_${os.getpid()}')
	defer {
		os.rmdir_all(base) or {}
	}
	for round in 0 .. 20 {
		parent := os.join_path(base, 'round_${round}', 'shared_root')
		mut threads := []thread bool{}
		for i in 0 .. 24 {
			threads << spawn mkdir_all_shared_ok(os.join_path(parent, 'build_${i}'))
		}
		results := threads.wait()
		assert results.all(it), 'round ${round}: a concurrent creation failed'
	}
}
