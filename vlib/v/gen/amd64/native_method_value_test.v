module amd64

import os
import v.util.vtest.native_fixture

fn test_native_bound_method_value() {
	$if !linux || !amd64 {
		return
	}
	path := os.join_path(os.vtmp_dir(), 'amd64_method_value_${os.getpid()}.v')
	output := path.all_before_last('.')
	test_compiler := output + '_compiler'
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
		os.rm(test_compiler) or {}
	}
	os.write_file(path, 'module main
struct P {
    x int
}
fn (p P) get() int {
    return p.x
}
fn call(f fn () int) int {
    return f()
}
fn main() {
    p := P{3}
    f := p.get
    assert f() == 3
    assert call(p.get) == 3
}
')!
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	compiled := native_fixture.run('amd64', compiler, test_compiler, [compiler, '-gc', 'none',
		'-b', 'amd64', '-o', output, path])
	assert compiled.exit_code == 0, compiled.output
	assert os.exists(output), compiled.output
	result := os.exec([output])
	assert result.exit_code == 0, result.output
}
