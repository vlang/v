// vtest build: linux && amd64

module amd64

import os
import v.util.vtest.native_fixture

const native_test_compiler = os.join_path(os.vtmp_dir(), 'amd64_slice_clone_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(native_test_compiler) or {}
}

fn exec_native(args []string) os.Result {
	return native_fixture.run('amd64', @VEXE, native_test_compiler, args)
}

// Implicit slice clones call the builtin `array.clone_static_to_depth`, which
// the native backends must build from source like any other used function.
fn test_native_implicit_slice_clones_copy_their_source() {
	$if linux && amd64 {
		path := os.join_path(os.vtmp_dir(), 'amd64_slice_clone_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, r'module main
fn C.exit(int)
struct Holder {
mut:
    items []int
}
fn main() {
    mut bytes := []u8{len: 8}
    for i in 0 .. 8 { bytes[i] = u8(i) }
    view := bytes[2..5]
    bytes[3] = 99
    if view.len != 3 || view[0] != 2 || view[1] != 3 || view[2] != 4 { C.exit(1) }
    values := [1, 2, 3, 4]
    mut tail := values[1..]
    tail[0] = 7
    if tail != [7, 3, 4] || values != [1, 2, 3, 4] { C.exit(2) }
    mut holder := Holder{
        items: values[1..3]
    }
    holder.items[0] = 8
    if holder.items != [8, 3] || values[1] != 2 { C.exit(3) }
    nested := [[1, 2], [3, 4], [5, 6]]
    mut inner := nested[1..]
    inner[0][0] = 9
    inner[1] << 7
    if inner != [[9, 4], [5, 6, 7]] || nested != [[1, 2], [3, 4], [5, 6]] { C.exit(4) }
}
')!
		compiled := exec_native([@VEXE, '-gc', 'none', '-nocache', '-b', 'amd64', '-o', output,
			path])
		assert compiled.exit_code == 0, compiled.output
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}
