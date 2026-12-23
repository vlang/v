module amd64

import os
import v.util.vtest.native_fixture

fn test_native_wide_integer_widening() {
	$if !linux || !amd64 {
		return
	}
	path := os.join_path(os.vtmp_dir(), 'amd64_wide_widening_${os.getpid()}.v')
	output := path.all_before_last('.')
	test_compiler := output + '_compiler'
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
		os.rm(test_compiler) or {}
	}
	os.write_file(path, 'module main
struct S {
mut:
    x i128
}
@[noinline]
fn is_five(x i128) bool {
    return x == 5
}
@[noinline]
fn from_literal() i128 {
    return 5
}
@[noinline]
fn negative_match(a i128) bool {
    return a == -5
}
@[noinline]
fn take_u(v u128) bool {
    return v == 5
}
fn main() {
    assert is_five(5)
    assert from_literal() == i128(5)
    mut y := i128(0)
    y = 5
    assert y == i128(5)
    mut a := [i128(0)]
    a[0] = 5
    assert a[0] == i128(5)
    mut s := S{}
    s.x = 5
    assert s.x == i128(5)
    assert negative_match(-5)
    assert take_u(5)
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
