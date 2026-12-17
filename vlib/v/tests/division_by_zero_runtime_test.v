import os
import v.cmdexec

const runtime_panic_program = r'module main

fn inner(x int) int {
	if x > 2 {
		panic("boom ${x}")
	}
	return x
}

fn middle(x int) int {
	return inner(x + 1)
}

fn divide(a int, b int) int {
	return a / b
}

fn modulo(a int, b int) int {
	return a % b
}

fn compound(divisor int, remainder bool) int {
	mut value := 3
	if remainder {
		value %= divisor
	} else {
		value /= divisor
	}
	return value
}

fn array_compound(divisor i64, remainder bool) i64 {
	mut values := [min_i64]
	if remainder {
		values[0] %= divisor
	} else {
		values[0] /= divisor
	}
	return values[0]
}

@[direct_array_access]
fn direct_array_compound(divisor i64, remainder bool) i64 {
	mut values := [min_i64]
	if remainder {
		values[0] %= divisor
	} else {
		values[0] /= divisor
	}
	return values[0]
}

fn backtrace_then_panic() {
	_ = print_backtrace_skipping_top_frames(0)
	panic("after backtrace")
}

fn show() {
	print_backtrace()
}

fn clear_for_scalar_store(mut values []i64) i64 {
	values.clear()
	return 42
}

fn check_scalar_array(mode string) {
	mut values := []i64{len: 1, cap: 2}
	if mode == "negative" || mode == "upper" {
		index := if mode == "negative" { -1 } else { 1 }
		values[index] = 42
	} else if mode == "clear" {
		values[0] = clear_for_scalar_store(mut values)
	} else if mode == "nogrow" {
		unsafe { values.flags.set(.nogrow) }
		values << 1
		values << 2
	} else {
		// A synthetic full header exercises the guard without allocating its capacity.
		unsafe { values.len = max_int; values.cap = max_int }
		values << 42
	}
}

fn main() {
	args := arguments()
	if args.len == 1 {
		println(middle(2))
		return
	}
	mode := args[1]
	match mode {
		"divide" { println(divide(1, 0)) }
		"modulo" { println(modulo(3, 0)) }
		"divide_assign" { println(compound(0, false)) }
		"modulo_assign" { println(compound(0, true)) }
		"array_divide" { println(array_compound(0, false)) }
		"array_modulo" { println(array_compound(0, true)) }
		"direct_array_divide" { println(direct_array_compound(0, false)) }
		"direct_array_modulo" { println(direct_array_compound(0, true)) }
		"backtrace" { backtrace_then_panic() }
		"show_backtrace" { show() }
		"addr2line" {
			eprintln("backtrace_addr2line_probe")
			print_backtrace()
		}
		"negative", "upper", "clear", "nogrow", "overflow" { check_scalar_array(mode) }
		else { panic("unknown panic probe") }
	}
}
'

fn test_runtime_panics_and_backtraces() ! {
	root := os.join_path(os.vtmp_dir(), 'division_by_zero_runtime_tests_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	bin_dir := os.join_path(root, 'bin')
	run_dir := os.join_path(root, 'run')
	os.mkdir_all(bin_dir)!
	os.mkdir_all(run_dir)!
	source_path := os.join_path(root, 'division_by_zero_program.v')
	os.write_file(source_path, runtime_panic_program)!
	environment := {
		'VCOLORS': 'never'
	}
	messages := {
		'divide':              'division by zero'
		'modulo':              'modulo by zero'
		'divide_assign':       'division by zero'
		'modulo_assign':       'modulo by zero'
		'array_divide':        'division by zero'
		'array_modulo':        'modulo by zero'
		'direct_array_divide': 'division by zero'
		'direct_array_modulo': 'modulo by zero'
		'backtrace':           'after backtrace'
	}
	suffix := $if windows { '.exe' } $else { '' }
	mut build_flags := []string{}
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// Use the shard's no-GC mode for both panic probes.
			build_flags << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Keep the inferred define order to share the module cache.
			build_flags << '-glibc'
		}
	}
	for debug in [false, true] {
		exe_path := if debug {
			os.join_path(bin_dir, 'backtrace_addr2line_probe${suffix}')
		} else {
			os.join_path(root, 'division_by_zero_test${suffix}')
		}
		flags := if debug { ['-g'] } else { []string{} }
		compilation := cmdexec.run_in_merged_with_env(@VEXE, [...flags, ...build_flags, '-o', exe_path,
			source_path], '', environment)
		assert compilation.exit_code == 0, 'compilation failed: ${compilation.output}'
		modes := if debug { ['divide'] } else { messages.keys() }
		for mode in modes {
			result := cmdexec.run_in_merged_with_env(exe_path, [mode], '', environment)
			assert result.exit_code != 0, '${mode} unexpectedly succeeded'
			normalized := result.output.replace('\r', '')
			assert normalized.contains('V panic: ${messages[mode]}'), normalized
			assert !normalized.to_lower().contains('runtime error:'), normalized
		}
		if debug {
			check_backtrace_from_path(bin_dir, run_dir)!
		} else {
			check_scalar_array_panics(exe_path, environment)
			check_panic_position_without_debug_info(exe_path, source_path, environment)
		}
	}
}

fn check_panic_position_without_debug_info(exe_path string, source_path string, environment map[string]string) {
	result := cmdexec.run_in_merged_with_env(exe_path, [], '', environment)
	assert result.exit_code == 1, result.output
	lines := result.output.replace('\r', '').split_into_lines()
	assert lines[0] == 'V panic: boom 3', result.output
	assert lines[1] == '     at: ${source_path.replace('\\', '/')}:5 in main.inner()', result.output
	$if macos {
		// libSystem's backtrace() works for every C compiler, TinyCC included.
		frames := lines.filter(it.ends_with('()') && !it.contains(' '))
		assert frames == ['inner()', 'middle()', 'main()'], result.output
		assert result.output.contains('(build with `-g` to see the .v line of every frame)'), result.output

		caller := cmdexec.run_in_merged_with_env(exe_path, ['show_backtrace'], '', environment)
		assert caller.exit_code == 0, caller.output
		caller_frames := caller.output.split_into_lines().filter(it.ends_with('()')
			&& !it.contains(' '))
		assert caller_frames == ['show()', 'main()'], caller.output
	}
}

fn check_scalar_array_panics(exe_path string, environment map[string]string) {
	messages := {
		'negative': 'array.set: index out of range'
		'upper':    'array.set: index out of range'
		'clear':    'array.set: index out of range'
		'nogrow':   'array.ensure_cap: array with the flag'
		'overflow': 'array.push: len bigger than max_int'
	}
	for mode, message in messages {
		result := cmdexec.run_in_merged_with_env(exe_path, [mode], '', environment)
		assert result.exit_code != 0, '${mode}: ${result.output}'
		assert result.output.contains(message), '${mode}: ${result.output}'
	}
}

fn check_backtrace_from_path(bin_dir string, run_dir string) ! {
	old_path := os.getenv('PATH')
	old_wd := os.getwd()
	defer {
		os.chdir(old_wd) or {}
		os.setenv('PATH', old_path, true)
	}
	os.setenv('PATH', '${bin_dir}${os.path_delimiter}${old_path}', true)
	os.chdir(run_dir)!
	// Keep argv[0] bare and the working directory outside the executable's directory.
	result := os.exec(['backtrace_addr2line_probe', 'addr2line'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('backtrace_addr2line_probe'), result.output
	assert !result.output.contains('addr2line:'), result.output
	assert !result.output.contains('No such file'), result.output
}
