// vtest batch: allowed
module main

import crypto.sha256
import os
import time
import v.cmdexec

// restore_cmdv_env puts `name` back to `previous`, or unsets it when it was not set.
fn restore_cmdv_env(name string, previous ?string) {
	if value := previous {
		os.setenv(name, value, true)
	} else {
		os.unsetenv(name)
	}
}

// launcher_environment is this test's environment with project pins bypassed, so that a
// `.vvmrc` above the checkout cannot change what a launcher subprocess prints.
fn launcher_environment() map[string]string {
	mut environment := os.environ()
	environment['V_SKIP_VVMRC'] = '1'
	return environment
}

fn test_merged_v_args_prepends_vflags_to_the_command_line() {
	previous := os.getenv_opt('VFLAGS')
	defer {
		restore_cmdv_env('VFLAGS', previous)
	}
	os.unsetenv('VFLAGS')
	assert merged_v_args() == os.args[1..]
	os.setenv('VFLAGS', '', true)
	assert merged_v_args() == os.args[1..]
	// VFLAGS is split like a shell line, and goes in front of the command line.
	os.setenv('VFLAGS', '-cc gcc -d "quoted value"', true)
	mut expected := ['-cc', 'gcc', '-d', 'quoted value']
	expected << os.args[1..]
	assert merged_v_args() == expected
}

fn test_an_invalid_vflags_is_reported_before_the_compiler_runs() {
	mut environment := launcher_environment()
	environment['VFLAGS'] = '-d "unterminated'
	result := cmdexec.run_in_merged_with_env(@VEXE, ['version'], os.getwd(), environment)
	assert result.exit_code == 1, result.output
	assert result.output.contains('invalid VFLAGS'), result.output
}

fn test_the_launcher_points_vexe_at_itself() {
	dir := os.join_path(os.vtmp_dir(), 'launcher_vexe_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'import os\n\nfn main() {\n\tprintln(os.getenv("VEXE"))\n}\n')!
	mut environment := launcher_environment()
	// A wrapper cannot keep naming itself through VEXE: the launcher resets it.
	environment['VEXE'] = os.join_path(dir, 'not-a-compiler')
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-silent', 'run', source], dir, environment)
	assert result.exit_code == 0, result.output
	assert os.real_path(result.output.trim_space()) == os.real_path(@VEXE), result.output
}

fn test_version_and_help_have_a_stable_shape() {
	environment := launcher_environment()
	for args in [['version'], ['-version'], ['--version']] {
		result := cmdexec.run_in_merged_with_env(@VEXE, args, os.getwd(), environment)
		assert result.exit_code == 0, result.output
		fields := result.output.trim_space().fields()
		assert fields.len == 3, result.output
		assert fields[0] == 'V', result.output
		assert fields[1] == v_version, result.output
		assert fields[2] != '', result.output
	}
	for args in [['help'], ['-h'], ['--help']] {
		result := cmdexec.run_in_merged_with_env(@VEXE, args, os.getwd(), environment)
		assert result.exit_code == 0, result.output
		assert result.output.starts_with('V is a tool for managing V source code.'), result.output
		assert result.output.contains('v [options] [command] [arguments]'), result.output
	}
	self_help := cmdexec.run_in_merged_with_env(@VEXE, ['help', 'self'], os.getwd(), environment)
	assert self_help.exit_code == 0, self_help.output
	expected := 'Usage: v self [options]\nRebuild V with the passed options.'
	assert self_help.output.trim_space() == expected, self_help.output
}

fn test_removed_commands_report_where_to_go() {
	environment := launcher_environment()
	get := cmdexec.run_in_merged_with_env(@VEXE, ['get', 'ui'], os.getwd(), environment)
	assert get.exit_code == 1, get.output
	assert get.output.contains('Use `v install` to install modules from vpm.vlang.io'), get.output
	interpret := cmdexec.run_in_merged_with_env(@VEXE, ['interpret', 'main.v'], os.getwd(),
		environment)
	assert interpret.exit_code == 1, interpret.output
	assert interpret.output.contains('The eval backend has been removed.'), interpret.output
}

fn test_find_command_skips_unknown_and_joined_options() {
	joined_index, joined_command := find_command(['-b=fastc', 'fmt', 'main.v'])
	assert joined_index == 1
	assert joined_command == 'fmt'
	unknown_index, unknown_command := find_command(['-unknown-flag', 'fmt', 'main.v'])
	assert unknown_index == 1
	assert unknown_command == 'fmt'
	missing_index, missing_command := find_command(['-unknown-flag', 'main.v'])
	assert missing_index == -1
	assert missing_command == ''
	// A joined value is one argument, so it never hides the command after it.
	output_index, output_command := find_command(['-o=fmt', 'test', '.'])
	assert output_index == 1
	assert output_command == 'test'
}

fn test_vvmrc_tool_option_values_are_not_taken_for_paths() {
	// A tool option that takes a value must not have that value read as a project path.
	for option in ['-f', '-o', '-os', '-theme-dir'] {
		assert vvmrc_option_consumes_value('doc', option, true), option
	}
	for option in ['-b', '-backend', '-path', '-worker'] {
		assert vvmrc_option_consumes_value('fmt', option, true), option
	}
	for option in ['-a', '-add', '--add', '-i', '-ignore', '--ignore', '-o', '-only-watch',
		'--only-watch', '-before', '--before', '-after', '--after'] {
		assert vvmrc_option_consumes_value('watch', option, true), option
	}
	// `v fix` and `v vet` own their arguments: none of their options is a compiler option value.
	assert !vvmrc_option_consumes_value('fix', '-w', true)
	assert !vvmrc_option_consumes_value('vet', '-o', true)

	workdir := os.getwd()
	dir := os.join_path(os.vtmp_dir(), 'vvmrc_option_values_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	// The theme folder exists, but it is the value of -theme-dir, not the target.
	args := ['doc', '-theme-dir', dir, 'main.v']
	doc_index, _ := find_command(args)
	assert vvmrc_command_target(args, doc_index) == workdir
	// `build` is a command prefix, so the file after it is the target.
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	build_index, _ := find_command(['build', source])
	assert vvmrc_command_target(['build', source], build_index) == source
}

fn test_compiler_args_before_program_stops_at_profile_value_and_raw_script() {
	assert compiler_args_before_program(['-profile', 'prof.txt', 'run', 'main.v', '-flag']) == [
		'-profile',
		'prof.txt',
		'run',
		'main.v',
	]
	assert compiler_args_before_program(['-raw-vsh-tmp-prefix', 'tmp', 'script', '-flag']) == [
		'-raw-vsh-tmp-prefix',
		'tmp',
		'script',
	]
	// A profile value is only taken as one when something after it is not an option.
	assert profile_option_consumes_value(['-profile', 'prof.txt', 'main.v'], 0)
	assert !profile_option_consumes_value(['-profile', 'prof.txt'], 0)
}

fn test_standalone_pgo_rejects_a_non_none_gc() {
	root := find_vroot(@FILE) or { panic('missing vroot') }
	source := os.join_path(root, 'vlib', 'v', 'v.v')
	assert !standalone_pgo_requested(['-prod', '-gc', 'boehm', '-o', 'v3', source], root)
	assert standalone_pgo_requested(['-prod', '-gc', 'none', '-o', 'v3', source], root)
}

fn test_find_vroot_rejects_a_folder_outside_a_v_tree() {
	dir := os.join_path(os.vtmp_dir(), 'find_vroot_outside_${os.getpid()}')
	os.mkdir_all(dir)!
	workdir := os.getwd()
	defer {
		os.chdir(workdir) or {}
		os.rmdir_all(dir) or {}
	}
	// The walk ends at the working folder when it gets that far, so run it from a folder
	// that is no V tree either.
	os.chdir(dir) or { panic(err) }
	assert find_vroot(dir) == none
}

fn test_prod_tool_build_args_skips_tinycc() {
	assert prod_tool_build_args('vfmt', ['-cc', 'tcc']) == none
	assert prod_tool_build_args('vfmt', ['-cc', 'gcc'])? == ['-cc', 'gcc', '-prod']
}

fn test_wasm_input_ignores_profile_values_and_needs_an_argument() {
	// The optional profile output is a value, not a wasm input.
	assert wasm_input(['-profile', '-', 'guest.wasm'])? == 2
	assert wasm_input([]) == none
}

fn test_compiler_bootstrap_needs_an_input() {
	root := find_vroot(@FILE) or { panic('missing vroot') }
	assert !compiler_bootstrap_requested(['-d', 'ownership'], root)
	assert !compiler_bootstrap_requested(['-gc', 'none'], root)
}

fn test_wipe_cache_options_and_target_uniqueness() {
	help := parse_wipe_cache_options([], ['-h'])!
	assert help.show_help
	// An explicit selector turns the default ones off.
	selected := parse_wipe_cache_options([], ['--tools'])!
	assert selected.tools
	assert !selected.vcache && !selected.vtmp && !selected.v3cache
	mut targets := []string{}
	mut seen := map[string]bool{}
	for path in ['a', 'a', 'b'] {
		append_unique_wipe_target(path, mut targets, mut seen)
	}
	assert targets == ['a', 'b']
}

fn test_recorded_inputs_reject_damaged_and_racy_manifests() {
	dir := os.join_path(os.vtmp_dir(), 'recorded_inputs_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	manifest := os.join_path(dir, 'inputs')
	sep := tool_cache_field_separator
	marker := os.join_path(dir, 'no-marker')
	// Blank lines between the recorded inputs are tolerated.
	os.write_file(manifest, '${tool_cache_manifest_version}\nstarted${sep}1\n\n' +
		'e${sep}${marker}${sep}missing\n')!
	assert recorded_inputs_changed(manifest) == ''
	// A row without a kind, a path and a stamp cannot be checked.
	os.write_file(manifest, '${tool_cache_manifest_version}\nstarted${sep}1\nf\n')!
	assert recorded_inputs_changed(manifest).contains('are not readable')
	// A file changed in the same second the build started is not trusted.
	source := os.join_path(dir, 'source.v')
	os.write_file(source, 'fn main() {}\n')!
	stamp := file_stamp(source)
	os.write_file(manifest, '${tool_cache_manifest_version}\nstarted${sep}0\n' +
		'f${sep}${source}${sep}${stamp}\n')!
	reason := recorded_inputs_changed(manifest)
	assert reason.contains(source), reason
	assert reason.contains('is not older than the build'), reason
}

fn test_module_directory_stamp_tells_a_module_from_a_file() {
	dir := os.join_path(os.vtmp_dir(), 'module_stamp_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	assert module_directory_stamp(dir).starts_with('directory:')
	file := os.join_path(dir, 'v.mod')
	os.write_file(file, 'module x\n')!
	assert module_directory_stamp(file) == 'not-directory'
	assert module_directory_stamp(os.join_path(dir, 'missing')) == file_stamp_missing
}

fn test_shared_test_compiler_refuses_to_copy_onto_itself() {
	dir := os.join_path(os.vtmp_dir(), 'shared_self_copy_${os.getpid()}')
	os.mkdir_all(dir)!
	old_compiler := os.getenv_opt(shared_test_compiler_env)
	old_source := os.getenv_opt(shared_test_compiler_source_env)
	defer {
		os.rmdir_all(dir) or {}
		restore_cmdv_env(shared_test_compiler_env, old_compiler)
		restore_cmdv_env(shared_test_compiler_source_env, old_source)
	}
	suffix := $if windows { '.exe' } $else { '' }
	source := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'v.v'))
	shared_compiler := os.join_path(dir, 'shared_v3${suffix}')
	os.write_file(shared_compiler, 'shared compiler')!
	os.chmod(shared_compiler, 0o755)!
	os.setenv(shared_test_compiler_env, shared_compiler, true)
	os.setenv(shared_test_compiler_source_env, source, true)
	args := ['-gc', 'none', '-o', shared_compiler, source]
	assert !reuse_shared_test_compiler(args)
	assert os.read_file(shared_compiler)! == 'shared compiler'
}

fn test_bundled_tool_binary_rejects_a_damaged_manifest() {
	mut saved := map[string]string{}
	for key in ambient_build_variables {
		if value := os.getenv_opt(key) {
			saved[key] = value
			os.unsetenv(key)
		}
	}
	defer {
		for key, value in saved {
			os.setenv(key, value, true)
		}
	}
	base := os.join_path(os.vtmp_dir(), 'bundled_manifest_${os.getpid()}')
	os.mkdir_all(os.join_path(base, 'cmd', 'tools'))!
	defer {
		os.rmdir_all(base) or {}
	}
	compiler := os.join_path(base, 'v' + tool_exe_suffix())
	tool := os.join_path(base, 'cmd', 'tools', 'vfmt' + tool_exe_suffix())
	source := os.join_path(base, 'cmd', 'tools', 'vfmt.v')
	os.write_file(compiler, 'compiler')!
	os.write_file(tool, 'tool')!
	os.write_file(source, 'fn main() {}\n')!
	$if !windows {
		os.chmod(tool, 0o755)!
	}
	now := time.now().unix()
	os.utime(compiler, now - 10, now - 10)!
	os.utime(tool, now, now)!
	os.utime(source, now - 20, now - 20)!
	manifest := os.join_path(base, 'cmd', 'tools', 'vfmt.sources')
	// A manifest needs rows and their footer.
	os.write_file(manifest, 'end\n')!
	assert bundled_tool_binary(base, 'vfmt', source, compiler, []) == none
	// Every row needs a kind, a hash and a path.
	rows := ['f', 'f']
	os.write_file(manifest, rows.join('\n') + '\nend ${sha256.hexhash(rows.join('\n'))}\n')!
	assert bundled_tool_binary(base, 'vfmt', source, compiler, []) == none
	// An unknown row kind is not trusted.
	unknown := 'x ${sha256.hexhash('')} some/path'
	unknown_rows := [unknown, unknown]
	os.write_file(manifest, unknown_rows.join('\n') + '\nend ${sha256.hexhash(unknown_rows.join('\n'))}\n')!
	assert bundled_tool_binary(base, 'vfmt', source, compiler, []) == none
}
