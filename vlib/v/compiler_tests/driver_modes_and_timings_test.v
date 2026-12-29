import os
import time
import v.cmdexec

fn run_show_timings_compiler(args []string) os.Result {
	// These short-lived timing probes can skip linking the GC runtime.
	mut compiler_args := ['-no-retry-compilation', '-cc', 'clang', '-gc', 'none', '-nocolor']
	compiler_args << args
	return cmdexec.run(@VEXE, compiler_args)
}

fn assert_compiler_timings(result os.Result, stages []string) {
	assert result.exit_code == 0, result.output
	assert result.output.contains('=== V compiler benchmark ==='), result.output
	lines := result.output.split_into_lines().filter(it.starts_with('  ') && it.contains(' ms'))
	for stage in stages {
		assert lines.any(it.trim_space().starts_with('${stage} ')), result.output
	}
	assert lines.any(it.trim_space().starts_with('total ')), result.output
	assert !result.output.contains('[ttime]'), result.output
	assert !result.output.contains('v.pref.lookup_path:'), result.output
	assert !result.output.contains('  > '), result.output
}

fn assert_binary_compiler_timings(result os.Result) {
	assert_compiler_timings(result, ['parse .v', 'check', 'cgen'])
	lines := result.output.split_into_lines().filter(it.starts_with('  ') && it.contains(' ms'))
	assert lines.any(it.trim_space().starts_with('tcc ') || it.trim_space().starts_with('cc ')), result.output
}

fn test_show_timings_reports_stages_without_verbose_output() {
	root := os.join_path(os.vtmp_dir(), 'show_timings_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	previous_environment := os.environ()
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	os.setenv('VFLAGS', '', true)
	defer {
		for name in ['V3CACHE', 'VFLAGS'] {
			if value := previous_environment[name] {
				os.setenv(name, value, true)
			} else {
				os.unsetenv(name)
			}
		}
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { println('hello timings') }\n")!
	// Literal-only programs bypass the cache. Reuse the argument-forwarding
	// program for the cold and warm builds so the run checks can reuse it too.
	run_source := os.join_path(root, 'forward_args.v')
	os.write_file(run_source, "fn main() {\n\targs := arguments()\n\tprintln('hello timings')\n\tif args.len > 1 {\n\t\tprintln(args[1..].join('|'))\n\t}\n}\n")!
	output := run_source.all_before_last('.v')

	// Finish the cold build before reusing its output for the warm build and runs.
	plain_job := spawn run_show_timings_compiler(['-nocache', '-o', os.join_path(root, 'plain'),
		source])
	nocache_job := spawn run_show_timings_compiler(['-show-timings', '-nocache', '-o',
		os.join_path(root, 'uncached'), source])
	cold := run_show_timings_compiler(['-show-timings', '-o', output, run_source])
	plain := plain_job.wait()
	nocache := nocache_job.wait()
	assert plain.exit_code == 0, plain.output
	assert plain.output == '', plain.output
	assert_binary_compiler_timings(nocache)

	assert_binary_compiler_timings(cold)
	assert !cold.output.contains('hello timings'), cold.output

	// Check both flag orders independently of the warm build.
	silent_first_job := spawn run_show_timings_compiler(['-silent', '-show-timings', '-o',
		os.join_path(root, 'silent_first'), source])
	silent_last_job := spawn run_show_timings_compiler(['-show-timings', '-silent', '-o',
		os.join_path(root, 'silent_last'), source])
	warm := run_show_timings_compiler(['-show-timings', '-o', output, run_source])
	silent_first := silent_first_job.wait()
	silent_last := silent_last_job.wait()
	assert_binary_compiler_timings(warm)
	for silent in [silent_first, silent_last] {
		assert silent.exit_code == 0, silent.output
		assert silent.output == '', silent.output
	}

	c_output := os.join_path(root, 'generated.c')
	// A flag after the run target belongs to the program and must not enable timings.
	forwarded_job := spawn run_show_timings_compiler(['run', run_source, '-show-timings'])
	checked_job := spawn run_show_timings_compiler(['-show-timings', '-check', source])
	syntax_job := spawn run_show_timings_compiler(['-show-timings', '-check-syntax', source])
	c_only := run_show_timings_compiler(['-show-timings', '-o', c_output, source])
	checked := checked_job.wait()
	syntax := syntax_job.wait()
	forwarded := forwarded_job.wait()
	assert forwarded.exit_code == 0, forwarded.output
	assert forwarded.output.trim_space() == 'hello timings\n-show-timings', forwarded.output
	assert_compiler_timings(c_only, ['parse .v', 'check', 'cgen'])
	assert os.is_file(c_output)
	c_source := os.read_file(c_output)!
	entry_point := $if windows { 'int wmain(' } $else { 'int main(' }
	assert c_source.contains(entry_point), c_source
	assert_compiler_timings(checked, ['parse .v', 'check'])
	assert_compiler_timings(syntax, ['parse'])

	stdout_c_job := spawn run_show_timings_compiler(['-show-timings', '-o', '-', source])
	plain_stdout_c_job := spawn run_show_timings_compiler(['-o', '-', source])
	run := run_show_timings_compiler(['-show-timings', 'run', run_source, '-show-timings'])
	stdout_c := stdout_c_job.wait()
	plain_stdout_c := plain_stdout_c_job.wait()
	assert stdout_c.exit_code == 0, stdout_c.output
	assert stdout_c.output.contains(entry_point), stdout_c.output
	assert !stdout_c.output.contains('=== V compiler benchmark ==='), stdout_c.output
	assert !stdout_c.output.contains('[ttime]'), stdout_c.output
	assert plain_stdout_c.exit_code == 0, plain_stdout_c.output
	assert stdout_c.output == plain_stdout_c.output, 'timings changed generated C stdout'

	assert_compiler_timings(run, ['parse .v', 'cgen', 'run'])
	assert 'hello timings' in run.output.split_into_lines(), run.output
	assert '-show-timings' in run.output.split_into_lines(), run.output
}

fn test_verbose_specialization_profiles_build_and_diagnostic_child() {
	root := os.join_path(os.vtmp_dir(), 'specialization_timings_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn twice[T](x T) T { return x + x }\nfn main() { println(twice(21)) }\n')!
	mut env := os.environ()
	env['VFLAGS'] = ''
	env['V_CHECK_INSTANCES_IN_BUILD'] = ''
	default_job := spawn cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-v', '-o',
		os.join_path(root, 'default.c'), source], root, env)
	mut process_env := env.clone()
	process_env['V_CHECK_INSTANCES_IN_BUILD'] = 'process'
	process_job := spawn cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-v', '-o',
		os.join_path(root, 'process.c'), source], root, process_env)
	summary := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-show-timings', '-o',
		os.join_path(root, 'summary.c'), source], root, process_env)
	for result in [default_job.wait(), process_job.wait()] {
		assert result.exit_code == 0, result.output
		lines := result.output.split_into_lines()
		for phase in ['build', 'diagnostic child'] {
			prefix := '  [ttime] specialization [${phase}] '
			assert lines.any(it.starts_with('${prefix}round=1 queued=') && it.contains('new_instances=')
				&& it.contains('drain_wall_us=')), result.output
			for work in ['instance_clone', 'type_substitution', 'type_resolution', 'call_resolution',
				'body_recheck', 'specialized_body_lowering', 'late_body_lowering'] {
				assert lines.any(it.starts_with('${prefix}${work} calls=')
					&& it.contains('summed_elapsed_us=')), result.output
			}
			assert lines.any(it.starts_with('${prefix}instance_clone calls=')
				&& !it.contains('calls=0 ')), result.output
		}
	}
	assert_compiler_timings(summary, ['monomorphize'])
}

const v_bin = @VEXE

fn driver_review_environment() map[string]string {
	mut environment := os.environ()
	environment['CFLAGS'] = ''
	environment['LDFLAGS'] = ''
	environment['VFLAGS'] = ''
	environment['VOSARGS'] = ''
	return environment
}

fn run_driver_review_process(program string, args []string, environment map[string]string) os.Result {
	return cmdexec.run_in_merged_with_env(program, args, '', environment)
}

fn test_driver_preserves_delegated_cli_modes() {
	requested_root := os.join_path(os.vtmp_dir(), 'v_driver_review_feedback_${os.getpid()}')
	os.rmdir_all(requested_root) or {}
	os.mkdir_all(requested_root) or { panic(err) }
	// Imported source diagnostics report physical paths on macOS.
	root := os.real_path(requested_root)
	defer {
		os.rmdir_all(root) or {}
	}
	include_dir := os.join_path(root, 'review headers')
	lib_dir := os.join_path(root, 'review libraries')
	os.mkdir_all(include_dir)!
	os.mkdir_all(lib_dir)!
	os.write_file(os.join_path(include_dir, 'review_env.h'), '#ifndef V3_REVIEW_ENV
#error CFLAGS define was not preserved
#endif

int review_env_value(void);
')!
	lib_source := os.join_path(root, 'review_env.c')
	lib_object := os.join_path(root, 'review_env.o')
	os.write_file(lib_source, 'int review_env_value(void) { return 73; }\n')!
	lib_compile := cmdexec.run('cc', ['-c', lib_source, '-o', lib_object])
	assert lib_compile.exit_code == 0, lib_compile.output
	archive := os.join_path(lib_dir, 'libreview_env.a')
	archive_build := cmdexec.run('ar', ['rcs', archive, lib_object])
	assert archive_build.exit_code == 0, archive_build.output
	environment_source := os.join_path(root, 'environment.v')
	os.write_file(environment_source, 'module main

#include "review_env.h"

fn C.review_env_value() int

fn main() {
	println(C.review_env_value())
}
')!
	environment_output := os.join_path(root, 'environment_program')
	mut environment := driver_review_environment()
	environment['CFLAGS'] = '-I "${include_dir}" -DV3_REVIEW_ENV=1'
	environment['LDFLAGS'] = '-L "${lib_dir}" -lreview_env'

	object_source := os.join_path(root, 'unit.v')
	os.write_file(object_source, "module main

@[export: 'review_answer']
pub fn answer() int {
	return 42
}
")!
	object_output := os.join_path(root, 'unit.o')

	environment_job := spawn run_driver_review_process(v_bin, ['-nocache', '-cc', 'cc', '-o',
		environment_output, environment_source], environment)
	// Boehm GC is the default, and its runtime is not linked into a plain `cc`
	// probe, so the object is built without a collector.
	object_compile := run_driver_review_process(v_bin, ['-nocache', '-cc', 'cc', '-gc', 'none',
		'-o', object_output, object_source], driver_review_environment())
	environment_compile := environment_job.wait()
	assert environment_compile.exit_code == 0, environment_compile.output
	environment_run := cmdexec.run(environment_output, [])
	assert environment_run.exit_code == 0, environment_run.output
	assert environment_run.output == '73\n', environment_run.output

	assert object_compile.exit_code == 0, object_compile.output
	assert os.is_file(object_output)
	probe_source := os.join_path(root, 'object_probe.c')
	probe_output := os.join_path(root, 'object_probe')
	os.write_file(probe_source, 'int review_answer(void);

int main(void) {
	return review_answer() == 42 ? 0 : 1;
}
')!
	probe_compile := cmdexec.run('cc', [probe_source, object_output, '-o', probe_output])
	assert probe_compile.exit_code == 0, probe_compile.output
	probe_run := cmdexec.run(probe_output, [])
	assert probe_run.exit_code == 0, probe_run.output

	cross_c_source := os.join_path(root, 'cross_target.v')
	cross_c_output := os.join_path(root, 'cross_target.c')
	os.write_file(cross_c_source, 'fn main() { println(42) }\n')!
	cross_target_os := if os.user_os() == 'windows' { 'linux' } else { 'windows' }
	first_root := os.join_path(root, 'modules_first')
	second_root := os.join_path(root, 'modules_second')
	os.mkdir_all(os.join_path(first_root, 'chosen'))!
	os.mkdir_all(os.join_path(second_root, 'chosen'))!
	os.write_file(os.join_path(first_root, 'chosen', 'chosen.v'), 'module chosen

pub fn value() int {
	return 11
}
')!
	os.write_file(os.join_path(second_root, 'chosen', 'chosen.v'), 'module chosen

pub fn value() int {
	return 82
}
')!
	path_source := os.join_path(root, 'path_order.v')
	os.write_file(path_source, 'module main

import chosen

fn main() {
	println(chosen.value())
}
')!
	path_output := os.join_path(root, 'path_order')
	printfn_source := os.join_path(root, 'printfn.v')
	os.write_file(printfn_source, 'module main

fn selected() int {
	return 3
}

fn ignored() int {
	return 4
}

fn main() {
	println(selected() + ignored())
}
')!
	printfn_output := os.join_path(root, 'printfn.c')
	main_printfn_output := os.join_path(root, 'printfn_main.c')

	// These uncached builds write separate outputs. Join them before checking results.
	cross_c_job := spawn run_driver_review_process(v_bin, ['-nocache', '-os', cross_target_os,
		'-o', cross_c_output, cross_c_source], driver_review_environment())
	printfn_job := spawn run_driver_review_process(v_bin, ['-silent', '-nocache', '-printfn',
		'main__selected', '-o', printfn_output, printfn_source], driver_review_environment())
	main_printfn_job := spawn run_driver_review_process(v_bin, ['-silent', '-nocache', '-printfn',
		'main__main', '-o', main_printfn_output, printfn_source], driver_review_environment())
	path_compile := run_driver_review_process(v_bin, ['-nocache', '-path',
		'${second_root}|${first_root}|@vlib', '-o', path_output, path_source],
		driver_review_environment())
	cross_c_compile := cross_c_job.wait()
	printfn_compile := printfn_job.wait()
	main_printfn_compile := main_printfn_job.wait()

	assert cross_c_compile.exit_code == 0, cross_c_compile.output
	assert os.is_file(cross_c_output)
	// A cross build still emits a complete program; the entry point is the target's
	// own (Windows programs are generated with the wide `wmain`).
	cross_c_text := os.read_file(cross_c_output)!
	cross_entry_point := if cross_target_os == 'windows' {
		'int wmain(int argc, wchar_t** argv)'
	} else {
		'int main(int argc, char** argv)'
	}
	assert cross_c_text.contains(cross_entry_point), cross_entry_point

	assert path_compile.exit_code == 0, path_compile.output
	path_run := cmdexec.run(path_output, [])
	assert path_run.exit_code == 0, path_run.output
	assert path_run.output == '82\n', path_run.output

	assert printfn_compile.exit_code == 0, printfn_compile.output
	assert printfn_compile.output.contains('selected('), printfn_compile.output
	assert !printfn_compile.output.contains('ignored('), printfn_compile.output
	generated_c := os.read_file(printfn_output)!
	assert generated_c.contains('selected(')
	assert generated_c.contains('ignored(')
	assert main_printfn_compile.exit_code == 0, main_printfn_compile.output
	host_entry_point := $if windows {
		'int wmain(int argc, wchar_t** argv)'
	} $else {
		'int main(int argc, char** argv)'
	}
	assert main_printfn_compile.output.contains(host_entry_point), main_printfn_compile.output

	js_source := os.join_path(root, 'alias.v')
	os.write_file(js_source, "fn main() {\n\tprintln('js alias')\n}\n")!
	js_output := os.join_path(root, 'alias.js')
	multi_extension_source := os.join_path(root, 'multi_extension.c.v')
	mut multi_extension_output := os.join_path(root, 'multi_extension')
	// A default Windows build appends .exe; the multi-extension source
	// still produces one binary, not a stray .c intermediate.
	$if windows {
		multi_extension_output += '.exe'
	}
	os.write_file(multi_extension_source, 'fn main() {}\n')!
	bounds_source := os.join_path(root, 'forced_bounds.v')
	bounds_output := os.join_path(root, 'forced_bounds')
	os.write_file(bounds_source, '@[direct_array_access]
fn unchecked_at(values []int, index int) int {
	return values[index]
}

fn main() {
	println(unchecked_at([1], 1))
}
')!

	js_job := spawn run_driver_review_process(v_bin, ['-b', 'js_node', '-o', js_output, js_source],
		driver_review_environment())
	multi_extension_job := spawn run_driver_review_process(v_bin,
		['-nocache', multi_extension_source], driver_review_environment())
	bounds_compile := run_driver_review_process(v_bin, ['-silent', '-nocache', '-force-bounds-checking',
		'-o', bounds_output, bounds_source], driver_review_environment())
	js_compile := js_job.wait()
	multi_extension_compile := multi_extension_job.wait()

	assert js_compile.exit_code == 0, js_compile.output
	assert os.is_file(js_output)

	assert multi_extension_compile.exit_code == 0, multi_extension_compile.output
	assert os.is_file(multi_extension_output)
	multi_extension_run := cmdexec.run(multi_extension_output, [])
	assert multi_extension_run.exit_code == 0, multi_extension_run.output
	assert !os.exists(os.join_path(root, 'multi_extension.c'))

	assert bounds_compile.exit_code == 0, bounds_compile.output
	bounds_run := cmdexec.run(bounds_output, [])
	assert bounds_run.exit_code != 0, bounds_run.output
	assert bounds_run.output.contains('index out of range'), bounds_run.output

	overflow_cases := {
		'add': 'fn checked(a i8, b i8) i8 { return a + b }\nfn main() { println(checked(i8(127), i8(1))) }\n'
		'sub': 'fn checked(a i8, b i8) i8 { return a - b }\nfn main() { println(checked(i8(-128), i8(1))) }\n'
		'mul': 'fn checked(a i8, b i8) i8 { return a * b }\nfn main() { println(checked(i8(64), i8(2))) }\n'
	}
	operations := overflow_cases.keys()
	mut overflow_outputs := []string{}
	for operation in operations {
		output := os.join_path(root, 'overflow_${operation}')
		os.write_file(output + '.v', overflow_cases[operation])!
		overflow_outputs << output
	}
	ignored_overflow_source := os.join_path(root, 'ignored_overflow.v')
	ignored_overflow_output := os.join_path(root, 'ignored_overflow')
	os.write_file(ignored_overflow_source, '@[ignore_overflow]
fn wrapping_add(value u32) u32 {
	return value + 1
}

fn main() {
	println(wrapping_add(u32(0xffffffff)))
}
')!

	// The arithmetic probes do not need the GC runtime.
	mut overflow_jobs := []thread os.Result{}
	for output in overflow_outputs {
		overflow_jobs << spawn run_driver_review_process(v_bin, ['-silent', '-nocache',
			'-check-overflow', '-gc', 'none', '-o', output, output + '.v'], driver_review_environment())
	}
	ignored_overflow_compile := run_driver_review_process(v_bin, ['-silent', '-nocache',
		'-check-overflow', '-gc', 'none', '-o', ignored_overflow_output, ignored_overflow_source],
		driver_review_environment())
	overflow_results := overflow_jobs.wait()
	for i, overflow_compile in overflow_results {
		operation := operations[i]
		assert overflow_compile.exit_code == 0, '${operation}: ${overflow_compile.output}'
		overflow_run := cmdexec.run(overflow_outputs[i], [])
		assert overflow_run.exit_code != 0, '${operation}: ${overflow_run.output}'
		// The checks call the `builtin.overflow` helpers, which panic like V does.
		assert overflow_run.output.contains('attempt to ${operation} with overflow'), '${operation}: ${overflow_run.output}'
	}
	assert ignored_overflow_compile.exit_code == 0, ignored_overflow_compile.output
	ignored_overflow_run := cmdexec.run(ignored_overflow_output, [])
	assert ignored_overflow_run.exit_code == 0, ignored_overflow_run.output
	assert ignored_overflow_run.output.trim_space() == '0', ignored_overflow_run.output

	warning_source := os.join_path(root, 'warning.v')
	os.write_file(warning_source, '@[deprecated]\nfn old() {}\n\nfn main() {\n\told()\n}\n')!
	warning_output := os.join_path(root, 'warning')
	parser_warning_source := os.join_path(root, 'parser_warning.v')
	os.write_file(parser_warning_source, 'fn main() {\n\t_ := typeof(1)\n}\n')!
	parser_warning_output := os.join_path(root, 'parser_warning')
	notice_source := os.join_path(root, 'notice.v')
	os.write_file(notice_source, 'fn unused() {}\n\nfn main() {}\n')!
	notice_output := os.join_path(root, 'notice')

	// Finish the normal builds before the strict checks reuse their outputs.
	warning_compile_job := spawn run_driver_review_process(v_bin, ['-silent', '-nocache', '-o',
		warning_output, warning_source], driver_review_environment())
	parser_warning_job := spawn run_driver_review_process(v_bin, ['-silent', '-nocache', '-o',
		parser_warning_output, parser_warning_source], driver_review_environment())
	notice_compile := run_driver_review_process(v_bin, ['-silent', '-nocache', '-o', notice_output,
		notice_source], driver_review_environment())
	warning_compile := warning_compile_job.wait()
	parser_warning := parser_warning_job.wait()
	assert warning_compile.exit_code == 0, warning_compile.output
	assert warning_compile.output.contains('warning:'), warning_compile.output
	assert parser_warning.exit_code == 0, parser_warning.output
	assert parser_warning.output.contains('warning:'), parser_warning.output
	assert notice_compile.exit_code == 0, notice_compile.output
	assert notice_compile.output.contains('notice:'), notice_compile.output

	warning_error_job := spawn run_driver_review_process(v_bin, ['-silent', '-nocache', '-W', '-o',
		warning_output, warning_source], driver_review_environment())
	parser_warning_error_job := spawn run_driver_review_process(v_bin, ['-silent', '-nocache',
		'-W', '-o', parser_warning_output, parser_warning_source], driver_review_environment())
	notice_error := run_driver_review_process(v_bin, ['-silent', '-nocache', '-N', '-o', notice_output,
		notice_source], driver_review_environment())
	warning_error := warning_error_job.wait()
	parser_warning_error := parser_warning_error_job.wait()
	assert warning_error.exit_code != 0, warning_error.output
	assert warning_error.output.contains('error:'), warning_error.output
	assert warning_error.output.contains('has been deprecated'), warning_error.output
	assert parser_warning_error.exit_code != 0, parser_warning_error.output
	assert parser_warning_error.output.contains('error:'), parser_warning_error.output
	assert parser_warning_error.output.contains('use e.g. `typeof(expr).name`'), parser_warning_error.output
	assert notice_error.exit_code != 0, notice_error.output
	assert notice_error.output.contains('error:'), notice_error.output
	assert notice_error.output.contains('unused function'), notice_error.output

	clean_impure_text_source := os.join_path(root, 'clean_impure_text.v')
	clean_impure_text_output := os.join_path(root, 'clean_impure_text')
	os.write_file(clean_impure_text_source,
		"// C.comment() and JS.comment()\nfn main() { println('C.foo JS.bar') }\n")!
	directory_project := os.join_path(root, 'impure_directory')
	os.mkdir_all(directory_project)!
	os.write_file(os.join_path(directory_project, 'main.v'),
		'module main\n\nfn main() { call_c() }\n')!
	directory_interop_file := os.join_path(directory_project, 'interop.v')
	os.write_file(directory_interop_file,
		"module main\n\nfn C.puts(&char) int\n\nfn call_c() { C.puts(c'impure') }\n")!
	import_project := os.join_path(root, 'impure_import')
	import_module := os.join_path(import_project, 'impurejs')
	os.mkdir_all(import_module)!
	os.write_file(os.join_path(import_project, 'main.v'),
		'module main\n\nimport impurejs\n\nfn main() { impurejs.call_js() }\n')!
	import_interop_file := os.join_path(import_module, 'impurejs.v')
	os.write_file(import_interop_file,
		'module impurejs\n\nfn JS.do_work()\n\npub fn call_js() { JS.do_work() }\n')!

	parser_warning_prod_job := spawn run_driver_review_process(v_bin, ['-silent', '-nocache', '-prod',
		'-o', parser_warning_output, parser_warning_source], driver_review_environment())
	clean_impure_text_job := spawn run_driver_review_process(v_bin, ['-silent', '-Wimpure-v', '-W',
		'-o', clean_impure_text_output, clean_impure_text_source], driver_review_environment())
	directory_impure_job := spawn run_driver_review_process(v_bin, ['-silent', '-Wimpure-v', '-W',
		'-o', os.join_path(root, 'impure_directory_output'), directory_project],
		driver_review_environment())
	import_impure := run_driver_review_process(v_bin, ['-silent', '-Wimpure-v', '-W', '-o',
		os.join_path(root, 'impure_import_output'), os.join_path(import_project, 'main.v')],
		driver_review_environment())
	clean_impure_text := clean_impure_text_job.wait()
	directory_impure := directory_impure_job.wait()
	parser_warning_prod := parser_warning_prod_job.wait()

	assert parser_warning_prod.exit_code != 0, parser_warning_prod.output
	assert parser_warning_prod.output.contains('error:'), parser_warning_prod.output
	assert parser_warning_prod.output.contains('use e.g. `typeof(expr).name`'), parser_warning_prod.output

	assert clean_impure_text.exit_code == 0, clean_impure_text.output

	assert directory_impure.exit_code != 0, directory_impure.output
	assert directory_impure.output.contains('C code will not be allowed in pure .v files'), directory_impure.output

	// Diagnostics spell Windows paths with `/`.
	assert directory_impure.output.replace('\\', '/').contains(directory_interop_file.replace('\\',
		'/')), directory_impure.output

	assert import_impure.exit_code != 0, import_impure.output
	assert import_impure.output.contains('JS code will not be allowed in pure .v files'), import_impure.output

	assert import_impure.output.replace('\\', '/').contains(import_interop_file.replace('\\',
		'/')), import_impure.output
}

fn test_driver_cache_separates_check_and_semantic_modes() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_cache_review_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	mut environment := driver_review_environment()
	environment['V3CACHE'] = os.join_path(root, 'cache')

	// None of these binaries run. Skip native runtime objects so the first
	// builds can populate the executable cache without an extra link.
	flags := ['-silent', '-gc', 'none', '-d', 'no_segfault_handler', '-d', 'no_backtrace']
	// Literal-only output bypasses the cache.
	check_source := os.join_path(root, 'check_only.v')
	check_output := os.join_path(root, 'check_only')
	os.write_file(check_source, 'fn main() {\n\tvalues := [1, 2, 3]\n\tprintln(values.len)\n}\n')!

	globals_source := os.join_path(root, 'globals.v')
	globals_output := os.join_path(root, 'globals')
	os.write_file(globals_source,
		'module main\n\n__global cached_global int\n\nfn main() {\n\tcached_global = 42\n\tprintln(cached_global)\n}\n')!

	translated_source := os.join_path(root, 'translated.v')
	translated_output := os.join_path(root, 'translated')
	os.write_file(translated_source,
		'module main\n\nfn next() int {\n\tmut static value := 0\n\tvalue++\n\treturn value\n}\n\nfn main() {\n\tprintln(next())\n}\n')!

	// Keep the uncached probe independent of the globals cache warmup.
	uncached_output := os.join_path(root, 'uncached_globals')
	uncached_job := spawn run_driver_review_process(v_bin, [...flags, '-no-parallel', '-nocache',
		'-o', uncached_output, globals_source], environment)

	// Warm the three independent entries before checking each mode against the shared cache.
	check_build := spawn run_driver_review_process(v_bin, [...flags, '-o', check_output, check_source], environment)
	globals_build := spawn run_driver_review_process(v_bin, [...flags, '-no-parallel', '-enable-globals',
		'-o', globals_output, globals_source], environment)
	warm_translated_cache := run_driver_review_process(v_bin, [...flags, '-translated', '-o',
		translated_output, translated_source], environment)
	warm_check_cache := check_build.wait()
	warm_globals_cache := globals_build.wait()
	uncached_strict_globals := uncached_job.wait()
	assert uncached_strict_globals.exit_code != 0, uncached_strict_globals.output
	assert warm_check_cache.exit_code == 0, warm_check_cache.output
	assert warm_globals_cache.exit_code == 0, warm_globals_cache.output
	assert warm_translated_cache.exit_code == 0, warm_translated_cache.output

	os.write_file(check_output, 'check-only-sentinel')!
	check_job := spawn run_driver_review_process(v_bin, [...flags, '-check', '-o', check_output,
		check_source], environment)
	globals_job := spawn run_driver_review_process(v_bin, [...flags, '-no-parallel', '-o',
		globals_output, globals_source], environment)
	strict_translated := run_driver_review_process(v_bin, [...flags, '-o', translated_output,
		translated_source], environment)
	check_only := check_job.wait()
	strict_globals := globals_job.wait()
	assert check_only.exit_code == 0, check_only.output
	assert os.read_file(check_output)! == 'check-only-sentinel'
	assert strict_globals.exit_code != 0, strict_globals.output
	assert strict_globals.output.contains('use `v -enable-globals ...` to enable globals'), strict_globals.output
	assert strict_translated.exit_code != 0, strict_translated.output
	assert strict_translated.output.contains('static variables are supported only in -translated mode'), strict_translated.output
}
