import os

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
	root := os.join_path(os.vtmp_dir(), 'v3_missing_test_function_${os.getpid()}')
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
			result := os.exec([@VEXE, ...build_flags, ...flags, '-o', output, path])
			assert result.exit_code == 1, result.output
			// Diagnostics show the real path with the host's path separator.
			location := '${os.real_path(path)}:${input.line}:1: error: '
			assert result.output.contains(location + missing_test_function_message), result.output
			assert result.output.count(missing_test_function_message) == 1, result.output
			assert !result.output.contains('V panic:'), result.output
		}
	}
}

fn test_active_test_functions_execute_and_keep_signature_validation() {
	root := os.join_path(os.vtmp_dir(), 'v3_active_test_function_${os.getpid()}')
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
	for serial in [false, true] {
		mut flags := []string{}
		if serial {
			flags << '-no-parallel'
		}
		output := os.join_path(root, 'active_${serial}')
		build := os.exec([@VEXE, ...build_flags, ...flags, '-d', 'missing_test_function_enabled',
			'-o', output, active, filtered])
		assert build.exit_code == 0, build.output
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		for marker in ['plain executed', 'option executed', 'result executed', 'enabled executed'] {
			assert run.output.contains(marker), run.output
		}
	}
	invalid_parameters := os.join_path(root, 'invalid_parameters_test.v')
	invalid_return := os.join_path(root, 'invalid_return_test.v')
	os.write_file(invalid_parameters, 'module main\n\nfn test_bad_parameters(value int) {}\n')!
	os.write_file(invalid_return, 'module main\n\nfn test_bad_return() int { return 1 }\n')!
	result := os.exec([@VEXE, ...build_flags, '-check', invalid_parameters, invalid_return])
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
