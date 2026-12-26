module native_fixture

import os

fn test_native_fixture_shares_backend_build_with_other_test_files() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'tsession_native_fixture_${os.getpid()}')
	os.mkdir_all(root)!
	old_vtmp := os.getenv_opt('VTMP')
	os.setenv('VTMP', root, true)
	defer {
		if value := old_vtmp {
			os.setenv('VTMP', value, true)
		} else {
			os.unsetenv('VTMP')
		}
		os.rmdir_all(root) or {}
	}
	compiler := os.join_path(root, 'compiler')
	builds := os.join_path(root, 'builds')
	fallback := os.join_path(root, 'fallback')
	os.write_file(fallback, '#!/bin/sh
if [ "$1" = "failure" ]; then
    echo "compiler error" >&2
    exit 2
fi
printf "fixture %s\\n" "$1"
')!
	os.chmod(fallback, 0o755)!
	os.write_file(compiler, '#!/bin/sh
if [ "$1" = "-gc" ]; then
    printf "%s\\n" "$6" >> ${os.quoted_path(builds)}
    while [ "$1" != "-o" ]; do shift; done
    shift
    cp ${os.quoted_path(fallback)} "$1"
    exit 0
fi
echo "unexpected request to the launcher" >&2
exit 1
')!
	os.chmod(compiler, 0o755)!

	for argument in ['first', 'second'] {
		result := run('arm64', compiler, os.join_path(root, argument), [
			compiler,
			argument,
		])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'fixture ${argument}'
	}
	shared_path := compiler_path('arm64', compiler, os.join_path(root, 'first'))
	assert os.is_executable(shared_path)
	second := compiler_path('arm64', compiler, os.join_path(root, 'second'))
	assert second == shared_path
	assert os.read_lines(builds)! == ['arm64']
	failure := run('arm64', compiler, os.join_path(root, 'first'), [compiler, 'failure'])
	assert failure.exit_code == 2
	assert failure.output.trim_space() == 'compiler error'
	amd64 := run('amd64', compiler, os.join_path(root, 'amd64'), [compiler, 'amd64'])
	assert amd64.exit_code == 0, amd64.output
	assert amd64.output.trim_space() == 'fixture amd64'
	assert os.read_lines(builds)! == ['arm64', 'amd64']
}

// far above any pid limit, so no process has it: OpenProcess refuses it as invalid
const absent_test_pid = 2147483644

// ended_pid starts a short process, waits for it and returns its pid, which then names no
// process until the system hands it out again.
fn ended_pid() int {
	mut p := os.new_process(@VEXE)
	p.set_args(['version'])
	p.set_redirect_stdio()
	p.run()
	pid := p.pid
	p.wait()
	p.close()
	return pid
}

fn test_process_has_ended_only_for_a_process_known_to_be_gone() {
	// The system may give the pid to a new process at once, so this tries a few.
	mut seen_ended := false
	for _ in 0 .. 5 {
		seen_ended = seen_ended || process_has_ended(ended_pid())
	}
	assert seen_ended
	assert process_has_ended(absent_test_pid)
	assert !process_has_ended(os.getpid())
	// The negative of a pid names a process group to kill(), and this one does not exist either.
	for pid in [0, -1, -absent_test_pid] {
		assert !process_has_ended(pid), 'pid ${pid}'
	}
	$if x64 || arm64 {
		// An int of 32 bits cannot hold these. The last one, cut to 32 bits, is the absent pid.
		for pid in [int(max_i32) + 1, 4294967297, absent_test_pid + 4294967296] {
			assert !process_has_ended(pid), 'pid ${pid}'
		}
	}
	$if !windows {
		// pid 1 (init) runs as root: kill() answers 0, or EPERM for another account.
		assert !process_has_ended(1)
	} $else {
		// pid 4 is System: OpenProcess answers access denied, or opens a running process.
		assert !process_has_ended(4)
	}
}

fn test_remove_stale_outputs_removes_only_files_of_ended_runs() {
	root := os.join_path(os.vtmp_dir(), 'native_fixture_stale_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	prefix := 'tool_v_'
	other_suffix := $if windows { '' } $else { '.exe' }
	// Four pids that no process has. Windows ignores the two low bits of a pid, so they differ
	// above those.
	dead := absent_test_pid
	dead_folder := absent_test_pid - 4
	dead_link := absent_test_pid - 8
	dead_other := absent_test_pid - 12
	// two removable files, so that a loop that looks at only one of the names fails
	removed := [os.join_path(root, '${prefix}${dead}${exe_suffix}'),
		os.join_path(root, '${prefix}${dead_other}${exe_suffix}')]
	mut kept := [
		'${prefix}${os.getpid()}${exe_suffix}', // a run that is still going
		'${prefix}${dead}${other_suffix}', // a wrong suffix: `.exe` on POSIX, none on Windows
		'${prefix}${dead}.bin', // another suffix of the length of `.exe`
		'${prefix}0${exe_suffix}',
		'${prefix}-1${exe_suffix}',
		'${prefix}${exe_suffix}',
		'${prefix}abc${exe_suffix}',
		'${prefix}${dead}x${exe_suffix}',
		'${prefix}0${dead}${exe_suffix}',
		'${prefix}+${dead}${exe_suffix}',
		'${prefix}4294967297${exe_suffix}', // wraps to pid 1 as an i32
		'${prefix}${i64(dead) + 4294967296}${exe_suffix}',
		'tool_w_${dead}${exe_suffix}', // another prefix of the same length
	].map(os.join_path(root, it))
	$if !windows {
		kept << os.join_path(root, '${prefix}1${exe_suffix}')
	}
	for path in kept {
		os.write_file(path, os.base(path))!
	}
	for path in removed {
		os.write_file(path, 'from an ended run')!
	}
	folder := os.join_path(root, '${prefix}${dead_folder}${exe_suffix}')
	os.mkdir(folder)!
	link := os.join_path(root, '${prefix}${dead_link}${exe_suffix}')
	mut made_link := true
	os.symlink(kept[0], link) or {
		// Windows may refuse a link to an account without the right to make one.
		$if windows {
			eprintln('skipping the link row: ${err}')
			made_link = false
		} $else {
			panic(err)
		}
	}

	remove_stale_outputs(root, prefix)

	for path in removed {
		assert !os.exists(path), path
	}
	for path in kept {
		assert os.exists(path), path
	}
	assert os.is_dir(folder)
	if made_link {
		assert os.is_link(link)
	}
	// a folder that cannot be listed is left alone
	remove_stale_outputs(os.join_path(root, 'missing'), prefix)
}

// check_names_after_a_skipped_one fills a folder with leftovers of ended runs and with names of
// one kind that remove_stale_outputs skips. In sorted and in reverse order a skipped name comes
// before a leftover, and an order that puts all 20 leftovers first is as good as impossible.
fn check_names_after_a_skipped_one(kind string) ! {
	root := os.join_path(os.vtmp_dir(), 'native_fixture_after_${kind}_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut leftovers := []string{}
	for i in 0 .. 20 {
		leftovers << os.join_path(root, 'tool_v_${2147480000 + 8 * i}${exe_suffix}')
	}
	mut skipped := []string{}
	for i in -1 .. 20 {
		pid := 2147480004 + 8 * i
		names := match kind {
			'prefix' { ['tool_u_${pid}${exe_suffix}', 'tool_w_${pid}${exe_suffix}'] }
			'suffix' { ['tool_v_${pid}.bin'] }
			'digits' { ['tool_v_${pid}x${exe_suffix}'] }
			else { ['tool_v_${pid}${exe_suffix}'] }
		}
		skipped << names.map(os.join_path(root, it))
	}
	for path in leftovers {
		os.write_file(path, 'from an ended run')!
	}
	for path in skipped {
		if kind == 'folder' {
			os.mkdir(path)!
		} else {
			os.write_file(path, kind)!
		}
	}
	remove_stale_outputs(root, 'tool_v_')
	for path in leftovers {
		assert !os.exists(path), path
	}
	for path in skipped {
		assert os.exists(path), path
	}
}

fn test_remove_stale_outputs_goes_on_after_a_name_it_skips() {
	for kind in ['prefix', 'suffix', 'digits', 'folder'] {
		check_names_after_a_skipped_one(kind)!
	}
}

fn test_remove_stale_folders_removes_only_folders_of_ended_runs() {
	root := os.join_path(os.vtmp_dir(), 'native_fixture_stale_folders_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	prefix := 'tool_dir_'
	dead := absent_test_pid
	dead_other := absent_test_pid - 4
	dead_file := absent_test_pid - 8
	dead_link := absent_test_pid - 12
	dead_file_link := absent_test_pid - 16
	// what a link inside a removed folder points at, which must survive it
	outside := os.join_path(root, 'outside')
	os.mkdir(outside)!
	outside_file := os.join_path(outside, 'keep')
	os.write_file(outside_file, 'outside')!
	// two removable folders, so that a loop that reads only some of the names fails in any order
	removed := [os.join_path(root, '${prefix}${dead}'), os.join_path(root, '${prefix}${dead_other}')]
	for path in removed {
		os.mkdir_all(os.join_path(path, 'nested'))!
		os.write_file(os.join_path(path, 'nested', 'file'), 'from an ended run')!
	}
	mut made_links := true
	os.symlink(outside, os.join_path(removed[0], 'link')) or {
		// Windows may refuse a link to an account without the right to make one.
		$if windows {
			made_links = false
		} $else {
			panic(err)
		}
	}
	mut kept := [
		'${prefix}${os.getpid()}', // a run that is still going
		'${prefix}${dead}.exe',
		'${prefix}0',
		'${prefix}-1',
		prefix,
		'${prefix}abc',
		'${prefix}${dead}x',
		'${prefix}0${dead}',
		'${prefix}+${dead}',
		'${prefix}4294967297', // wraps to pid 1 as an i32
		'${prefix}${i64(dead) + 4294967296}',
		'tool_dix_${dead}', // another prefix of the same length
	].map(os.join_path(root, it))
	$if !windows {
		kept << os.join_path(root, '${prefix}1')
	}
	for path in kept {
		os.mkdir(path)!
	}
	file := os.join_path(root, '${prefix}${dead_file}')
	os.write_file(file, 'a file, not a folder')!
	folder_link := os.join_path(root, '${prefix}${dead_link}')
	file_link := os.join_path(root, '${prefix}${dead_file_link}')
	if made_links {
		os.symlink(outside, folder_link)!
		os.symlink(outside_file, file_link)!
	}

	remove_stale_folders(root, prefix)

	for path in removed {
		assert !os.exists(path), path
	}
	for path in kept {
		assert os.is_dir(path), path
	}
	assert os.is_file(file)
	if made_links {
		assert os.is_link(folder_link)
		assert os.is_link(file_link)
	}
	assert os.read_file(outside_file)! == 'outside'
	// a folder that cannot be listed is left alone
	remove_stale_folders(os.join_path(root, 'missing'), prefix)
}
