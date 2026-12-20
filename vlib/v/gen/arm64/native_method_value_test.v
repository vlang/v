module arm64

import os
import v.util.vtest.native_fixture

fn test_native_bound_method_value() {
	$if !macos || !arm64 {
		return
	}
	path := os.join_path(os.vtmp_dir(), 'arm64_method_value_${os.getpid()}.v')
	output := path.all_before_last('.')
	test_compiler := output + '_compiler'
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
		os.rm(test_compiler) or {}
	}
	os.write_file(path, 'module main
struct Counter {
mut:
    n int
}
fn (mut c Counter) bump(by int) {
    c.n += by
}
fn main() {
    mut c := &Counter{2}
    bump := c.bump
    bump(5)
    assert c.n == 7
}
')!
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	compiled := native_fixture.run('arm64', compiler, test_compiler, [compiler, '-gc', 'none',
		'-b', 'arm64', '-o', output, path])
	assert compiled.exit_code == 0, compiled.output
	assert os.exists(output), compiled.output
	result := os.exec([output])
	assert result.exit_code == 0, result.output
}
