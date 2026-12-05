import os
import v.cmdexec

fn test_fastc_nested_offsetof_preserves_integer_field_names() {
	root := os.join_path(os.vtmp_dir(), 'fastc_nested_integer_offsetof_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main

struct Layout {
	prefix u8
	usize u64
	isize u32
}

struct Control {
	prefix u8
	first u64
	second u32
}

fn identity(value int) int { return value }
fn equal(left int, right int) bool { return left == right }

fn main() {
	usize := 31
	isize := -17
	assert equal(identity(int(__offsetof(Layout, usize))), int(__offsetof(Control, first)))
	assert equal(identity(int(__offsetof(Layout, isize))), int(__offsetof(Control, second)))
	offsets := [int(__offsetof(Layout, usize)), int(__offsetof(Layout, isize))]
	assert offsets[0] == int(__offsetof(Control, first))
	assert offsets[1] == int(__offsetof(Control, second))
	assert equal(usize, 31)
	assert equal(isize, -17)
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-nocache', '-o',
		program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}
