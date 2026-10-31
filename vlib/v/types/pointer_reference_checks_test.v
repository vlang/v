module types

import os

fn test_local_fixed_array_shadowing_global_cannot_escape() {
	root := os.join_path(os.vtmp_dir(), 'global_borrow_shadow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main
__global values = [3, 5]!
fn main() {
	values := [7, 9]!
	pointer := &values[0]
	_ = pointer
}
')!
	for flags in ['', '-no-parallel -nocache'] {
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-enable-globals',
			'-check', root])
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot reference fixed array'), result.output
	}
}

@[unsafe]
fn test_cast_fixed_array_borrow_can_be_passed_to_a_call() {
	root := os.join_path(os.vtmp_dir(), 'cast_borrow_call_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn use_ptr(p voidptr) bool { return p != unsafe { nil } }
fn use_addr(a u64) bool { return a != 0 }
fn main() {
	mut raw := [4]u8{}
	_ = use_ptr(voidptr(&raw[0]))
	_ = use_addr(u64(&raw[1]) + 2)
}
')!
	for flags in ['', '-no-parallel -nocache'] {
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-check', root])
		assert result.exit_code == 0, result.output
	}
}
