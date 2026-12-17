module amd64

import os

fn test_native_sizeof_literal_expressions() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_sizeof_literals_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		path := os.join_path(root, 'main.v')
		os.write_file(path, "const string_size = sizeof('hello')
const int_size = sizeof(42)
const bool_size = sizeof(true)
const rune_size = sizeof(`€`)
const float_size = sizeof(1.5)
const c_size = sizeof(c'hello')
const raw_size = sizeof(r'hello')
fn main() {
    assert sizeof('hello') == 24
    assert sizeof(42) == 4
    assert sizeof(true) == 4
    assert sizeof(`€`) == 4
    assert sizeof(1.5) == 8
    assert sizeof(c'hello') == 6
    assert sizeof(r'hello') == 24
    assert sizeof(2147483648) == 8
    assert sizeof(0xffffffff) == 4
    assert sizeof(0x100000000) == 8
    assert string_size == 24
    assert int_size == 4
    assert bool_size == 4
    assert rune_size == 4
    assert float_size == 8
    assert c_size == 6
    assert raw_size == 24
    s := 'hello'
    assert s.len == 5
    assert sizeof(s) == 24
    assert sizeof(int) == 8
}")!
		for flags in [[]string{}, ['-prod']] {
			result := os.exec([@VEXE, '-gc', 'none', '-b', 'amd64', ...flags, 'run', path])
			assert result.exit_code == 0, result.output
		}
	}
}
