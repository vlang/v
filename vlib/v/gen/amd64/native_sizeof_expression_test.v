// vtest build: linux && amd64

module amd64

import os

fn test_native_sizeof_arithmetic_expression() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_sizeof_expression_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		os.write_file(path, 'fn main() {
	a := u8(1)
	println(sizeof(a + int(1)))
	println(sizeof(a + 1))
	println(sizeof(a))
}')!
		for flags in [[]string{}, ['-prod']] {
			result := os.exec([@VEXE, '-b', 'amd64', ...flags, 'run', path])
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == '8\n1\n1', result.output
		}
	}
}
