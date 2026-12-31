import os

const bug_dir = os.join_path(os.vtmp_dir(), 'vbug_paths_${os.getpid()}')
const exe_suffix = $if windows { '.exe' } $else { '' }
const bug_tool = os.join_path(bug_dir, 'bug_fixture' + exe_suffix)

fn testsuite_begin() {
	os.mkdir_all(bug_dir)!
	// Exercise argument parsing and the actual compile/run steps offline. Stop
	// before the interactive report and use an empty root for the vdbg fallback.
	source := os.read_file(os.join_path(@VEXEROOT, 'cmd', 'tools', 'vbug.v'))!
	assert source.contains('expected_result := readline.read_line')
	fixture := source.all_before('expected_result := readline.read_line')
		.replace('import readline', '')
		.replace('vroot := @VMODROOT', 'vroot := os.dir(os.executable())')
		.replace('vdoctor_output := get_vdoctor_output(is_verbose)', 'vdoctor_output := "offline"') +
		'\n}\n'
	path := os.join_path(bug_dir, 'bug_fixture.v')
	os.write_file(path, fixture)!
	tools := os.join_path(@VEXEROOT, 'cmd', 'tools')
	build := os.exec([@VEXE, '-path', '@vlib|${tools}', '-o', bug_tool, path])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(bug_dir) or {}
}

fn test_runs_program_in_directory_with_spaces() {
	dir := os.join_path(bug_dir, 'my project')
	os.mkdir_all(dir)!
	source := os.join_path(dir, 'hello.v')
	os.write_file(source, "fn main() { println('fixture ran') }\n")!
	result := os.exec([bug_tool, 'bug', '-y', source])
	assert result.output.split_into_lines().contains('fixture ran'), result.output
	assert !os.exists(os.join_path(dir, 'hello' + exe_suffix))
}

fn test_runs_and_removes_custom_output_only() {
	source := os.join_path(bug_dir, 'hello.v')
	os.write_file(source, "fn main() { println('fixture ran') }\n")!
	default_path := os.join_path(bug_dir, 'hello' + exe_suffix)
	os.write_file(default_path, 'untouched')!
	for output in ['app', 'other app'] {
		path := os.join_path(bug_dir, output + exe_suffix)
		result := os.exec([bug_tool, 'bug', '-y', '-o', path, source])
		assert result.output.split_into_lines().contains('fixture ran'), result.output
		assert !os.exists(path)
		assert os.read_file(default_path)! == 'untouched'
	}
}

fn test_non_building_commands_keep_existing_output() {
	source := os.join_path(bug_dir, 'check.v')
	os.write_file(source, "fn main() { println('stale executable') }\n")!
	path := os.join_path(bug_dir, 'existing' + exe_suffix)
	build := os.exec([@VEXE, '-o', path, source])
	assert build.exit_code == 0, build.output
	for flag in ['-check', '-check-syntax', '-print-v-files', '-print-watched-files', '-dump-target',
		'-h', '--help', '-version', '--version'] {
		flags := if flag in ['-h', '--help'] { [flag, 'build'] } else { [flag] }
		result := os.exec([bug_tool, 'bug', '-y', ...flags, '-o', path, source])
		assert result.exit_code == 0, result.output
		assert !result.output.contains('> Run using:'), result.output
		assert os.exists(path), flag
	}
}

fn test_directory_output_strips_backend_suffix() {
	source := os.join_path(bug_dir, 'hello.c.v')
	os.write_file(source, "fn main() { println('fixture ran') }\n")!
	out := os.join_path(bug_dir, 'out') + os.path_separator
	result := os.exec([bug_tool, 'bug', '-y', '-o', out, source])
	assert result.output.split_into_lines().contains('fixture ran'), result.output
	assert !os.exists(os.join_path(out, 'hello' + exe_suffix))
}

fn test_implicit_output_follows_source_symlink() {
	$if !windows {
		source := os.join_path(bug_dir, 'target.v')
		link := os.join_path(bug_dir, 'link.v')
		os.write_file(source, "fn main() { println('fixture ran') }\n")!
		os.symlink(source, link)!
		result := os.exec([bug_tool, 'bug', '-y', link])
		assert result.output.split_into_lines().contains('fixture ran'), result.output
		assert !os.exists(os.join_path(bug_dir, 'target'))
	}
}

fn test_long_output_flag() {
	source := os.join_path(bug_dir, 'long.v')
	os.write_file(source, "fn main() { println('fixture ran') }\n")!
	path := os.join_path(bug_dir, 'explicit' + exe_suffix)
	result := os.exec([bug_tool, 'bug', '-y', '-output', path, source])
	assert result.output.split_into_lines().contains('fixture ran'), result.output
	assert !os.exists(path)
}
