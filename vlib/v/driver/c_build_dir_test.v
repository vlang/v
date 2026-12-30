module driver

import os

fn test_next_build_removes_abandoned_staging_but_keeps_concurrent_builds() {
	root := os.join_path(os.vtmp_dir(), 'cc_staging_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	base := if os.user_os() == 'windows' { 'a.b.exe' } else { 'a.b' }
	output := os.join_path(root, base)
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}')!
	args := [@VEXE, '-nocache', '-gc', 'none', '-o', output, source]
	dir := os.join_path(root, v3_cc_dir_name(base, false, '${os.getpid()}.2.3'))
	v3_create_c_build_dir(dir, true)!
	defer { v3_release_c_build_dir(dir) }
	assert os.is_file(os.join_path(dir, v3_c_build_dir_marker))
	staged := os.join_path(dir, 'src.c')
	os.write_file(staged, 'in progress')!
	concurrent := os.exec(args)
	assert concurrent.exit_code == 0, concurrent.output
	assert os.read_file(staged)! == 'in progress'
	// Simulate process exit without the normal cleanup. The files remain
	// but the lock is free, even though the PID still exists.
	v3_release_c_build_dir(dir)
	retry := os.exec(args)
	assert retry.exit_code == 0, retry.output
	assert !os.exists(dir)
}

fn test_staging_cleanup_skips_unowned_directories_and_links() {
	root := os.join_path(os.vtmp_dir(), 'cc_unowned_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	prefix := os.join_path(root, '.app.v3cc.')
	unmarked := prefix + '1.2.3'
	os.mkdir(unmarked)!
	os.write_file(os.join_path(unmarked, 'src.c'), 'keep')!
	mut keep := [prefix + 'cg', prefix + 'cg.prev', prefix + '1.x.3', prefix + '1.2.3.4',
		prefix + '${os.getpid()}.2.4', os.join_path(root, '.app2.v3cc.1.2.3')]
	for dir in keep {
		os.mkdir(dir)!
		os.write_file(os.join_path(dir, v3_c_build_dir_marker), '')!
		os.write_file(os.join_path(dir, v3_c_build_lock_name), '')!
	}
	foreign := prefix + '1.2.8'
	v3_create_c_build_dir(foreign, true)!
	v3_release_c_build_dir(foreign)
	os.write_file(os.join_path(foreign, 'src.c'), 'incomplete')!
	os.write_file(os.join_path(foreign, 'notes.txt'), 'keep')!
	keep << foreign
	nested := prefix + '1.2.9'
	v3_create_c_build_dir(nested, true)!
	v3_release_c_build_dir(nested)
	os.mkdir(os.join_path(nested, 'out'))!
	os.write_file(os.join_path(nested, 'out', 'notes.txt'), 'keep')!
	keep << nested
	invalid := prefix + '1.2.5'
	os.mkdir(invalid)!
	os.write_file(os.join_path(invalid, v3_c_build_lock_name), '')!
	os.write_file(os.join_path(invalid, v3_c_build_dir_marker), 'user file')!
	keep << invalid
	$if !windows {
		link := prefix + '1.2.6'
		os.symlink(keep[0], link)!
		keep << link
		linked_marker := prefix + '1.2.7'
		os.mkdir(linked_marker)!
		os.write_file(os.join_path(linked_marker, v3_c_build_lock_name), '')!
		os.symlink(os.join_path(keep[0], v3_c_build_dir_marker),
			os.join_path(linked_marker, v3_c_build_dir_marker))!
		keep << linked_marker
		linked_lock := prefix + '1.2.10'
		os.mkdir(linked_lock)!
		os.write_file(os.join_path(linked_lock, v3_c_build_dir_marker), '')!
		os.symlink(os.join_path(keep[0], v3_c_build_lock_name),
			os.join_path(linked_lock, v3_c_build_lock_name))!
		keep << linked_lock
	}
	v3_cleanup_stale_c_build_dirs(os.join_path(root, 'app'))
	assert os.read_file(os.join_path(foreign, 'src.c'))! == 'incomplete'
	assert os.read_file(os.join_path(foreign, 'notes.txt'))! == 'keep'
	assert os.read_file(os.join_path(nested, 'out', 'notes.txt'))! == 'keep'
	assert os.read_file(os.join_path(unmarked, 'src.c'))! == 'keep'
	for dir in keep {
		assert os.is_file(os.join_path(dir, v3_c_build_dir_marker)), dir
	}
}
