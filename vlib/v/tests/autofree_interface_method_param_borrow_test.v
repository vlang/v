import os

// With -autofree, a method of an interface borrows a parameter when the method
// of each implementation does. Then the caller frees a temporary argument, such
// as `t.store.put(i, new_page(i))`, also when another method passes it on.
const autofree_interface_method_param_borrow_source = "module main

struct Page {
	data []u8
}

interface Store {
mut:
	put(n int, page Page)
}

struct Mem {
mut:
	total int
}

fn (mut m Mem) put(n int, page Page) {
	m.total += n + page.data.len
}

struct Tree {
mut:
	store Store
}

fn (mut t Tree) put_page(n int, page Page) {
	t.store.put(n, page)
}

fn new_page(n int) Page {
	return Page{
		data: []u8{len: n + 1}
	}
}

fn forward(mut t Tree, i int) {
	t.put_page(i, new_page(i))
}

fn direct(mut t Tree, i int) {
	t.store.put(i, new_page(i))
}

fn main() {
	mut t := Tree{
		store: Mem{}
	}
	eprintln('BEGIN forward')
	for i in 0 .. 3 {
		forward(mut t, i)
	}
	eprintln('END forward')
	eprintln('BEGIN direct')
	for i in 0 .. 3 {
		direct(mut t, i)
	}
	eprintln('END direct')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_interface_method_param_borrow() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interface_method_param_borrow_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interface_method_param_borrow_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['forward', 'direct'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
