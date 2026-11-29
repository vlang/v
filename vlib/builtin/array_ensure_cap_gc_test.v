module builtin

import os
import v.cmdexec

const ensure_cap_probe = 'fn main() {
	mut a := []int{}
	a << 1
	a << 2
	println(a.len)
}
'

fn ensure_cap_body(c_code string) string {
	start := c_code.index('void array__ensure_cap(array* a, i64 required) {') or { return '' }
	tail := c_code[start..]
	end := tail.index('\n}') or { return tail }
	return tail[..end]
}

fn test_array_growth_frees_old_buffer_without_gc() {
	root := os.join_path(os.vtmp_dir(), 'array_ensure_cap_gc_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'probe.v')
	os.write_file(source, ensure_cap_probe)!

	nogc_c := os.join_path(root, 'nogc.c')
	nogc := cmdexec.run(@VEXE, ['-gc', 'none', '-o', nogc_c, source])
	assert nogc.exit_code == 0, nogc.output
	nogc_body := ensure_cap_body(os.read_file(nogc_c) or { panic(err) })
	assert nogc_body.contains('free_unaliased(a->data)'), nogc_body
	// Without a GC the `.noslices` promise is not required, so no `.noslices`
	// branch may disable the free.
	assert !nogc_body.contains('free_old_data = false;'), nogc_body

	gc_c := os.join_path(root, 'gc.c')
	gc := cmdexec.run(@VEXE, ['-gc', 'boehm', '-o', gc_c, source])
	assert gc.exit_code == 0, gc.output
	gc_body := ensure_cap_body(os.read_file(gc_c) or { panic(err) })
	// With a GC, keep the old buffer unless the caller promised no slices.
	assert gc_body.contains('free_old_data = false;'), gc_body
}
