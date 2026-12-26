module c

import os
import v.cmdexec

const large_fixed_default_source = 'struct Item {
	a u32
	b u32 = 1
	c u32
	d u32
}

struct SlabPage[T] {
	items [1024]T
	used  u32
}

struct SharedPage {
mut:
	plain [32]Item
	items shared [32]Item
}

fn make_page[T]() &SlabPage[T] {
	return &SlabPage[T]{}
}

fn main() {
	p := make_page[Item]()
	assert p.used == 0
	assert p.items[0].b == 1
	assert p.items[1023].b == 1
	page := SharedPage{}
	assert page.plain[31].b == 1
	rlock page.items {
		assert page.items[0].b == 1
		assert page.items[31].b == 1
	}
	println(p.used)
}
'

fn test_large_fixed_array_defaults_use_loop_instead_of_unrolling() {
	dir := os.join_path(os.vtmp_dir(), 'v_large_fixed_default_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	source_path := os.join_path(dir, 'main.v')
	os.write_file(source_path, large_fixed_default_source) or { panic(err) }
	c_path := os.join_path(dir, 'main.c')
	res := cmdexec.run(@VEXE, ['-o', c_path, source_path])
	assert res.exit_code == 0, res.output
	code := os.read_file(c_path) or { panic(err) }
	assert code.contains('main__SlabPage_Item* make_page_T_Item(void) {'), code
	fn_body := code.all_after('main__SlabPage_Item* make_page_T_Item(void) {').all_before('\n}')
	// One default expression in a C loop, not 1024 unrolled compound literals.
	assert fn_body.count('(main__Item){.b = 1}') == 1, fn_body
	assert fn_body.contains('for (int ') && fn_body.contains('< 1024; ++'), fn_body
	run_res := cmdexec.run(@VEXE, ['run', source_path])
	assert run_res.exit_code == 0, run_res.output
	assert run_res.output.trim_space() == '0', run_res.output
}
