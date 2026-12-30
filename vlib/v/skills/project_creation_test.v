import os
import v.cmdexec

const project_root = os.join_path(os.vtmp_dir(), 'project_creation_${os.getpid()}')
const creator = os.join_path(project_root, 'vcreate' + $if windows { '.exe' } $else { '' })

fn testsuite_begin() {
	os.mkdir_all(project_root)!
	build := os.exec([@VEXE, '-o', creator, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vcreate')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(project_root) or {}
}

fn test_new_library_rejects_invalid_names_before_writing() {
	for name in ['1app', 'my.app', 'my/app', 'match', 'fn', '_private', 'myAPP'] {
		result := cmdexec.run_in_merged(creator, ['new', '--lib', name], project_root)
		assert result.exit_code != 0, name
		assert result.output.contains('invalid library module name'), result.output
		assert !os.exists(os.join_path(project_root, name))
	}
}

fn test_init_library_checks_the_directory_name_before_writing() {
	for name in ['2d_tools', 'match'] {
		dir := os.join_path(project_root, name)
		os.mkdir_all(dir)!
		result := cmdexec.run_in_merged(creator, ['init', '--lib'], dir)
		assert result.exit_code != 0, result.output
		assert result.output.contains('invalid library module name `${name}`'), result.output
		assert os.ls(dir)!.len == 0
	}
	dir := os.join_path(project_root, 'my-lib')
	os.mkdir_all(dir)!
	result := cmdexec.run_in_merged(creator, ['init', '--lib'], dir)
	assert result.exit_code == 0, result.output
	assert os.read_file(os.join_path(dir, 'my_lib', 'my_lib.v'))!.starts_with('module my_lib\n')
}

fn test_project_creation_without_git() {
	path := os.join_path(project_root, 'empty')
	os.mkdir_all(path)!
	for verb in ['new', 'init'] {
		dir := os.join_path(project_root, verb)
		os.mkdir_all(dir)!
		args := if verb == 'new' { ['new', 'demo'] } else { ['init'] }
		result := cmdexec.run_in_merged_with_env(creator, args, dir, {
			'PATH': path
		})
		assert result.exit_code == 0, result.output
		project := if verb == 'new' { os.join_path(dir, 'demo') } else { dir }
		assert os.is_file(os.join_path(project, 'v.mod'))
		assert os.is_file(os.join_path(project, '.gitignore'))
		assert !os.exists(os.join_path(project, '.git'))
	}
}

fn test_init_reuses_parent_git_worktree() {
	git := os.find_abs_path_of_executable('git') or { return }
	dir := os.join_path(project_root, 'repo', 'tool')
	os.mkdir_all(dir)!
	init := os.exec([git, 'init', '-q', os.dir(dir)])
	assert init.exit_code == 0, init.output
	result := cmdexec.run_in_merged(creator, ['init'], dir)
	assert result.exit_code == 0, result.output
	assert !os.exists(os.join_path(dir, '.git'))
	assert os.is_file(os.join_path(dir, '.gitignore'))
}

fn test_init_library_sources_are_visible_to_git() {
	git := os.find_abs_path_of_executable('git') or { return }
	dir := os.join_path(project_root, 'work')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'foo' }\n")!
	result := cmdexec.run_in_merged(creator, ['init', '--lib'], dir)
	assert result.exit_code == 0, result.output
	status := os.exec([git, '-C', dir, 'status', '--short', '--untracked-files=all'])
	assert status.exit_code == 0, status.output
	assert status.output.contains('foo/foo.v'), status.output
	assert status.output.contains('tests/square_test.v'), status.output
}

fn test_library_imports_survive_special_filename_markers() {
	for name in ['load_test', 'user_windows', 'service_arm64', 'data_d_flag', 'normal_name'] {
		result := cmdexec.run_in_merged(creator, ['new', '--lib', '--agents-md', name], project_root)
		assert result.exit_code == 0, result.output
		dir := os.join_path(project_root, name)
		check := cmdexec.run_in_merged(@VEXE, ['-check', 'tests/square_test.v'], dir)
		assert check.exit_code == 0, check.output
		filename := if name == 'normal_name' {
			'normal_name.v'
		} else {
			name.replace('_', '-') + '.v'
		}
		assert os.read_file(os.join_path(dir, filename))!.starts_with('module ${name}\n')
		assert os.read_file(os.join_path(dir, 'AGENTS.md'))!.contains('`${filename}` is the module root')
	}
}

fn test_init_web_preserves_existing_files_and_creates_missing_ones() {
	for keep in ['assets/main.css', 'templates/index.html'] {
		dir := os.join_path(project_root, 'web_' + os.file_ext(keep).trim_left('.'))
		path := os.join_path(dir, keep)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, 'custom content')!
		result := cmdexec.run_in_merged(creator, ['init', '--web'], dir)
		assert result.exit_code == 0, result.output
		assert os.read_file(path)! == 'custom content'
		for file in ['main.v', 'assets/main.css', 'templates/index.html'] {
			assert os.read_file(os.join_path(dir, file))!.len > 0
		}
	}
}
