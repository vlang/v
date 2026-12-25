import os

// A recursive function that forwards a scalar parameter three times must not
// explore an exponential number of escape proofs (#35996).
const recursive_scalar_param_source = 'fn walk(level int, n int) int {
	mut total := level
	if n > 1 {
		total += walk(level, n - 1)
	}
	if n > 2 {
		total += walk(level, n - 2)
	}
	if n > 3 {
		total += walk(level, n - 3)
	}
	return total
}

fn main() {
	println(walk(1, 5))
}
'

fn test_ownership_recursive_scalar_param_compiles_quickly() {
	root := os.join_path(os.vtmp_dir(), 'ownership_recursive_scalar_param_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, recursive_scalar_param_source)!
	for flag in ['-autofree', '-ownership'] {
		output := os.join_path(root, 'program_${flag.all_after('-')}')
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', flag]
		$if windows {
			args << '-cc'
			args << 'gcc'
		}
		args << '-o'
		args << output
		args << source
		build := os.exec(args)
		assert build.exit_code == 0, '${flag}: ${build.output}'
		run := os.exec([output])
		assert run.exit_code == 0, '${flag}: ${run.output}'
		assert run.output.trim_space() == '15', '${flag}: ${run.output}'
	}
}
