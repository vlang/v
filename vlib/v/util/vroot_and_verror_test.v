module util

import os

fn restore_env(name string, value string) {
	if value == '' {
		os.unsetenv(name)
	} else {
		os.setenv(name, value, true)
	}
}

fn test_set_vroot_folder_sets_vexe_and_marks_child_processes() {
	old_vexe := os.getenv_opt('VEXE') or { '' }
	old_vchild := os.getenv_opt('VCHILD') or { '' }
	defer {
		restore_env('VEXE', old_vexe)
		restore_env('VCHILD', old_vchild)
	}
	root := os.join_path(os.vtmp_dir(), 'util_vroot_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	vname := if os.user_os() == 'windows' { 'v.exe' } else { 'v' }
	os.write_file(os.join_path_single(root, vname), '')!
	os.unsetenv('VEXE')
	os.setenv('VCHILD', '', true)
	set_vroot_folder(root)
	assert os.getenv('VEXE') == os.real_path(os.join_path_single(root, vname))
	assert os.getenv('VCHILD') == 'true'
	// An already configured VEXE is kept: the child stays with the compiler
	// that started it.
	os.setenv('VEXE', 'configured', true)
	set_vroot_folder(root)
	assert os.getenv('VEXE') == 'configured'
	assert os.getenv('VCHILD') == 'true'
}

fn test_verror_prints_to_stderr_and_exits_with_failure() {
	root := os.join_path(os.vtmp_dir(), 'util_verror_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'verror_program.v')
	text := [
		'import v.util',
		'',
		'fn main() {',
		"\tutil.verror('my kind', 'my message')",
		'}',
	].join('\n')
	os.write_file(source, text)!
	exe_ext := $if windows { '.exe' } $else { '' }
	binary := os.join_path(root, 'verror_program${exe_ext}')
	build := os.exec([@VEXE, '-cc', 'gcc', '-memory-limit', '2G', '-o', binary, source])
	assert build.exit_code == 0, build.output
	result := os.exec([binary])
	assert result.exit_code == 1, result.output
	assert result.output.contains('my kind: my message'), result.output
}
