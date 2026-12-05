import os
import v.cmdexec

const arithmetic_panic_program = r'import os

fn divide(a int, b int) int {
	return a / b
}

fn modulo(a int, b int) int {
	return a % b
}

fn inner() {
	_ = print_backtrace_skipping_top_frames(0)
	panic("after backtrace")
}

fn main() {
	match os.args[1] {
		"divide" { println(divide(1, 0)) }
		"modulo" { println(modulo(3, 0)) }
		"backtrace" { inner() }
		"addr2line" {
			eprintln("backtrace_addr2line_probe")
			print_backtrace()
		}
		else { panic("unknown panic probe") }
	}
}
'

fn test_arithmetic_and_backtrace_panics() ! {
	root := os.join_path(os.vtmp_dir(), 'division_by_zero_runtime_tests_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	bin_dir := os.join_path(root, 'bin')
	run_dir := os.join_path(root, 'run')
	os.mkdir_all(bin_dir)!
	os.mkdir_all(run_dir)!
	source_path := os.join_path(root, 'division_by_zero_program.v')
	os.write_file(source_path, arithmetic_panic_program)!
	environment := {
		'VCOLORS': 'never'
	}
	messages := {
		'divide':    'division by zero'
		'modulo':    'modulo by zero'
		'backtrace': 'after backtrace'
	}
	suffix := $if windows { '.exe' } $else { '' }
	for debug in [false, true] {
		exe_path := if debug {
			os.join_path(bin_dir, 'backtrace_addr2line_probe${suffix}')
		} else {
			os.join_path(root, 'division_by_zero_test${suffix}')
		}
		flags := if debug { ['-g'] } else { []string{} }
		compilation := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-o', exe_path, source_path],
			'', environment)
		assert compilation.exit_code == 0, 'compilation failed: ${compilation.output}'
		modes := if debug { ['divide'] } else { ['divide', 'modulo', 'backtrace'] }
		for mode in modes {
			result := cmdexec.run_in_merged_with_env(exe_path, [mode], '', environment)
			assert result.exit_code != 0, '${mode} unexpectedly succeeded'
			normalized := result.output.replace('\r', '')
			assert normalized.contains('V panic: ${messages[mode]}'), normalized
			assert !normalized.to_lower().contains('runtime error:'), normalized
		}
		if debug {
			check_backtrace_from_path(bin_dir, run_dir)!
		}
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
