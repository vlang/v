import arrays.parallel
import os
import v.cmdexec
import v.gen.c.naming

// diagnostics_without_input_path replaces the path of `input_file` in compiler `output` with
// a placeholder. Diagnostics spell paths with `/`, while os.real_path() uses `\` on Windows,
// so both are compared with `/`.
fn diagnostics_without_input_path(output string, input_file string) string {
	return output.replace('\\', '/').replace(os.real_path(input_file).replace('\\', '/'),
		'<input>')
}

fn building_v_diagnostic_args() []string {
	mut args := ['-nocache', '-nocolor']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			args << ['-gc', 'none']
		}
		$if glibc ? {
			if job == 'sanitize-memory-clang' {
				args << ['-d', 'glibc']
			} else if job == 'sanitize-address-clang-without-gc' {
				// Use the glibc selection already made for this test wrapper.
				args << '-glibc'
			}
		}
	}
	return args
}

fn test_ordinary_v_v_file_has_the_same_checker_errors_as_app_v() {
	dir := os.join_path(os.vtmp_dir(), 'v_building_v_name_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := "struct Foo {\n\tname string\n}\nfn rename(f Foo) Foo {\n\tf.name = 'renamed'\n\treturn f\n}\nfn main() {\n\tprintln(rename(Foo{'a'}).name)\n}\n"
	app_file := os.join_path(dir, 'app.v')
	v_file := os.join_path(dir, 'v.v')
	os.write_file(app_file, source)!
	os.write_file(v_file, source)!
	args := building_v_diagnostic_args()
	for check_only in [true, false] {
		mode := fn [dir, check_only] (name string) []string {
			return if check_only { ['-check'] } else { ['-o', os.join_path(dir, name)] }
		}
		app_job := spawn os.exec([@VEXE, ...args, ...mode('invalid_app'), app_file])
		v_job := spawn os.exec([@VEXE, ...args, ...mode('invalid_v'), v_file])
		forced := os.exec([@VEXE, ...args, '-building-v', ...mode('invalid_forced'), v_file])
		app := app_job.wait()
		v := v_job.wait()
		assert app.exit_code != 0, app.output
		assert v.exit_code != 0, v.output
		assert app.output.contains('field `name` of struct `Foo` is immutable'), app.output
		assert app.output.contains('`f` is immutable'), app.output
		assert diagnostics_without_input_path(app.output, app_file) == diagnostics_without_input_path(v.output,
			v_file), v.output
		assert forced.exit_code != 0, forced.output
		assert forced.output.contains('field `name` of struct `Foo` is immutable'), forced.output
		assert forced.output.contains('`f` is immutable'), forced.output
		assert !forced.output.contains('C compilation error'), forced.output
	}
}

fn test_cmd_v_build_reports_errors_from_an_isolated_source_file() {
	dir := os.join_path(os.vtmp_dir(), 'v_building_v_diagnostics_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	probe := os.join_path(dir, 'compiler_probe.v')
	os.write_file(probe, "fn selfhost_diagnostic_probe() {\n\tzz_probe := 'abc'\n\tzz_probe = 5\n\teprintln(zz_probe.nope)\n}\n")!
	compiler_source := os.join_path(@VEXEROOT, 'cmd', 'v')
	args := building_v_diagnostic_args()
	args_with_input := ['-file-list', probe, compiler_source]
	check := spawn os.exec([@VEXE, ...args, '-check', ...args_with_input])
	build := os.exec([@VEXE, ...args, '-o', os.join_path(dir, 'invalid_compiler'), ...args_with_input])
	for result in [check.wait(), build] {
		assert result.exit_code != 0, result.output
		assert result.output.contains('`zz_probe` is immutable'), result.output
		assert result.output.contains('cannot assign to `zz_probe`: expected `string`, not `int literal`'), result.output
		assert result.output.contains('`string` has no property `nope`'), result.output
		assert !result.output.contains('C compilation error'), result.output
	}
}

fn test_building_v_reports_reachable_dependency_errors() {
	root := os.join_path(os.vtmp_dir(), 'v_selfhost_dependency_errors_${os.getpid()}')
	modules := os.join_path(root, 'modules')
	app := os.join_path(root, 'app')
	os.mkdir_all(os.join_path(modules, 'dep'))!
	os.mkdir_all(app)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(modules, 'dep', 'dep.v'), 'module dep\npub fn value() string {\n\tprobe := "abc"\n\tprobe = 5\n\treturn probe.nope\n}\n')!
	entry := os.join_path(app, 'v.v')
	os.write_file(entry, 'import dep\nfn main() { println(dep.value()) }\n')!
	for mode in [['-check'], ['-o', os.join_path(root, 'invalid')]] {
		mut process := os.new_process(@VEXE)
		mut arguments := [...building_v_diagnostic_args(), '-building-v']
		arguments << mode
		arguments << entry
		process.set_args(arguments)
		mut environment := os.environ()
		environment['VMODULES'] = modules
		process.set_environment(environment)
		process.set_redirect_stdio()
		process.run()
		process.wait()
		output := process.stdout_slurp() + process.stderr_slurp()
		assert process.code != 0, output
		process.close()
		assert output.contains('dep.v:') && output.contains('`probe` is immutable'), output
		assert output.contains('cannot assign to `probe`: expected `string`, not `int literal`'), output
		assert output.contains('`string` has no property `nope`'), output
		assert !output.contains('C compilation error'), output
	}
}

const missing_test_function_message = 'a _test.v file should have *at least* one `test_` function'

struct MissingTestFunctionInput {
	name   string
	source string
	line   int = 1
}

fn signature_fixture_build_flags() []string {
	mut flags := ['-nocache', '-no-retry-compilation', '-nocolor']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			flags << ['-gc', 'none']
		}
		$if glibc ? {
			if job == 'sanitize-memory-clang' {
				flags << ['-d', 'glibc']
			} else if job == 'sanitize-address-clang-without-gc' {
				// Reuse the test wrapper's libc selection for its child compilers.
				flags << '-glibc'
			}
		}
	}
	return flags
}

fn test_test_files_without_active_functions_report_located_errors() {
	root := os.join_path(os.vtmp_dir(), 'v_missing_test_function_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	build_flags := signature_fixture_build_flags()
	inputs := [
		MissingTestFunctionInput{ name: 'empty', source: '' },
		MissingTestFunctionInput{ name: 'module_only', source: 'module main\n' },
		MissingTestFunctionInput{ name: 'type_only', source: 'module main\n\ntype Count = int\n' },
		MissingTestFunctionInput{ name: 'const_only', source: 'module main\n\nconst test_count = 1\n' },
		MissingTestFunctionInput{
			name:   'excluded'
			source: 'module main\n\n\$if missing_test_function_enabled ? {\n\tfn test_enabled() { assert true }\n}\n'
		},
		MissingTestFunctionInput{ name: 'helper', source: 'module main\n\nfn helper() {}\n', line: 3 },
	]
	mut commands := [][]string{}
	mut locations := []string{}
	// Alternate the parser mode for the unconditional inputs. The excluded
	// function exercises compile-time selection in both modes.
	for index, input in inputs {
		path := os.join_path(root, '${input.name}_test.v')
		os.write_file(path, input.source)!
		modes := if input.name == 'excluded' { [false, true] } else { [index % 2 == 1] }
		for serial in modes {
			mut flags := []string{}
			if serial {
				flags << '-no-parallel'
			}
			output := os.join_path(root, '${input.name}_${serial}')
			commands << [@VEXE, ...build_flags, ...flags, '-o', output, path]
			// Diagnostics show the real path with the host's path separator.
			locations << '${os.real_path(path)}:${input.line}:1: error: '
		}
	}
	for i, result in parallel.amap(commands, os.exec, workers: 4) {
		assert result.exit_code == 1, result.output
		assert result.output.contains(locations[i] + missing_test_function_message), result.output
		assert result.output.count(missing_test_function_message) == 1, result.output
		assert !result.output.contains('V panic:'), result.output
	}
}

fn test_active_test_functions_execute_and_keep_signature_validation() {
	root := os.join_path(os.vtmp_dir(), 'v_active_test_function_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	build_flags := signature_fixture_build_flags()
	active := os.join_path(root, 'active_test.v')
	os.write_file(active, 'module main

fn test_plain() {
	println("plain executed")
	assert 2 + 2 == 4
}

fn test_option() ? {
	println("option executed")
	assert true
}

fn test_result() ! {
	println("result executed")
	assert true
}
')!
	filtered := os.join_path(root, 'filtered_test.v')
	os.write_file(filtered, 'module main

\$if missing_test_function_enabled ? {
	fn test_enabled() {
		println("enabled executed")
		assert true
	}
}
')!
	invalid_parameters := os.join_path(root, 'invalid_parameters_test.v')
	invalid_return := os.join_path(root, 'invalid_return_test.v')
	os.write_file(invalid_parameters, 'module main\n\nfn test_bad_parameters(value int) {}\n')!
	os.write_file(invalid_return, 'module main\n\nfn test_bad_return() int { return 1 }\n')!
	mut builds := []thread os.Result{}
	mut outputs := []string{}
	for serial in [false, true] {
		mut flags := []string{}
		if serial {
			flags << '-no-parallel'
		}
		output := os.join_path(root, 'active_${serial}')
		outputs << output
		builds << spawn os.exec([@VEXE, ...build_flags, ...flags, '-d', 'missing_test_function_enabled',
			'-o', output, active, filtered])
	}
	result := os.exec([@VEXE, ...build_flags, '-check', invalid_parameters, invalid_return])
	for i, build in builds.wait() {
		assert build.exit_code == 0, build.output
		run := os.exec([outputs[i]])
		assert run.exit_code == 0, run.output
		for marker in ['plain executed', 'option executed', 'result executed', 'enabled executed'] {
			assert run.output.contains(marker), run.output
		}
	}
	assert result.exit_code == 1, result.output
	for path, diagnostic in {
		invalid_parameters: 'test functions should take 0 parameters'
		invalid_return:     'test functions should either return nothing at all, or be marked to return `?` or `!`'
	} {
		location := os.real_path(path)
		assert result.output.contains('${location}:3:1: error: invalid test signature: ${diagnostic}'), result.output
	}
	assert !result.output.contains(missing_test_function_message), result.output
	assert !result.output.contains('V panic:'), result.output
}

fn test_unused_compiler_entry_and_worker_helpers_leave_generated_c() ! {
	root := os.join_path(os.vtmp_dir(), 'unused_compiler_import_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	// One build gives both the binary and, through -keepc, the C it was compiled from.
	program := 'unused_compiler_import_${os.getpid()}'
	binary := os.join_path(root, program + $if windows { '.exe' } $else { '' })
	environment := {
		'VFLAGS': ''
	}
	mut args := ['-no-retry-compilation', '-nocache', '-keepc']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
	}
	os.write_file(source, 'import v.driver\nfn main() { println(driver.project_backend_flag) }\n')!
	tmp := os.vtmp_dir()
	existing := os.ls(tmp)!.filter(it.starts_with('${program}.') && it.ends_with('.tmp.c'))
	built := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', binary, source], @VEXEROOT,
		environment)
	kept := os.ls(tmp)!.filter(it.starts_with('${program}.') && it.ends_with('.tmp.c')
		&& it !in existing)
	defer {
		for file in kept {
			os.rm(os.join_path(tmp, file)) or {}
		}
	}
	assert built.exit_code == 0, built.output
	assert kept.len == 1, 'expected one kept C file for ${binary}, got ${kept}'
	generated := os.read_file(os.join_path(tmp, kept[0]))!
	assert generated.contains('project_backend_flag')
	for name in ['driver.run', 'c.gen_expr_lvalue', 'c.FlatGen.gen_fn_items_scoped_batches',
		'markused.CallCollector.collect_bodies_scoped_batches',
		'parser.Parser.precollect_parallel_comptime_consts', 'types.TypeChecker.check_scoped_batches'] {
		declaration := 'void ${naming.c_name(name)}('
		assert !generated.contains(declaration), declaration
	}
	executed := cmdexec.run(binary, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output.trim_space() == '-v3-internal-project-backend', executed.output
}
