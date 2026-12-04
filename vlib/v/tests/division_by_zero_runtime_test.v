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
		else { panic("unknown panic probe") }
	}
}
'

fn test_arithmetic_and_backtrace_panics() ! {
	root := os.join_path(os.vtmp_dir(), 'division_by_zero_runtime_tests_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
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
		exe_path := os.join_path(root, 'division_by_zero_test_${debug}${suffix}')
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
	}
}
