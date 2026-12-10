module main

import os
import v.cmdexec
import v.tempname

fn meta_default_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'meta_default_${name}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	return root
}

fn test_default_comptime_preserves_program_arguments() {
	root := meta_default_root('arguments')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os
fn answer() int {
	mut total := 0
	for i in 1 .. 7 { total += i * 2 }
	return total
}
const value = $comptime(answer())
fn main() {
	assert value == 42
	println(os.args[1..].join("|"))
}
')!
	result := cmdexec.run_with_timeout(@VEXE, ['-silent', 'run', source, '-meta', '--meta',
		'argument with spaces'], 180_000)
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '-meta|--meta|argument with spaces', result.output
}

fn test_removed_meta_options_are_rejected_before_compiler_and_tool_dispatch() {
	root := meta_default_root('removed_flags')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	for flag in ['-meta', '--meta'] {
		for args in [[flag, source], [flag, 'help', 'build-c'], [flag, 'test', root]] {
			result := cmdexec.run_with_timeout(@VEXE, args, 30_000)
			assert result.exit_code != 0, result.output
			assert result.output.contains('unknown option `${flag}`'), result.output
		}
		environment, timed_out := cmdexec.run_merged_timed_with_env(@VEXE, ['help', 'build-c'],
			30_000, {
				'VFLAGS': flag
			}, false)
		assert !timed_out, environment.output
		assert environment.exit_code != 0, environment.output
		assert environment.output.contains('unknown option `${flag}`'), environment.output
	}
}

fn test_default_comptime_honors_evaluation_limits_from_arguments_and_environment() {
	root := meta_default_root('limit')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'program.c')
	os.write_file(source, 'fn endless() int {
	for {}
	return 0
}
const value = $comptime(endless())
fn main() { println(value) }
')!
	result := cmdexec.run_with_timeout(@VEXE, ['-meta-limit', '2000', '-o', output, source],
		180_000)
	assert result.exit_code != 0, result.output
	assert result.output.contains('exceeded'), result.output
	assert !result.output.contains('timed out'), result.output
	assert !os.exists(output)
	environment, timed_out := cmdexec.run_merged_timed_with_env(@VEXE, ['-o', output, source],
		180_000, {
			'VFLAGS': '-meta-limit 2000'
		}, false)
	assert !timed_out, environment.output
	assert environment.exit_code != 0, environment.output
	assert environment.output.contains('exceeded'), environment.output
	assert !os.exists(output)
}

fn test_default_comptime_works_in_inline_source_and_scripts() {
	root := meta_default_root('inline_script')!
	defer { os.rmdir_all(root) or {} }
	code := 'println($comptime(6 * 7))'
	for args in [['-e', code], ['-e=${code}']] {
		result := cmdexec.run_in_with_timeout(@VEXE, args, root, 180_000)
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '42', result.output
	}
	script := os.join_path(root, 'main.vsh')
	os.write_file(script, 'import os
assert $comptime(6 * 7) == 42
println(os.args[1..].join("|"))
')!
	result := cmdexec.run_with_timeout(@VEXE, [script, '-meta', '--meta'], 180_000)
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '-meta|--meta', result.output
}

fn test_default_comptime_reuses_staged_stdin_source() {
	root := meta_default_root('stdin')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'input.v')
	os.write_file(source, 'println($comptime(6 * 7))\n')!
	mut process := os.new_process(@VEXE)
	defer { process.close() }
	process.set_args(['run', '-'])
	process.set_work_folder(root)
	process.set_stdin_path(source)
	process.set_redirect_stdio()
	process.run()
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	assert process.code == 0, output
	assert output.trim_space() == '42', output
}
