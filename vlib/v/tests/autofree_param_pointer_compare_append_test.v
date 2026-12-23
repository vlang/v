import os

// With -autofree, a comparison of a pointer of the parameter (such as
// `page.data.data == m.last`) and an append of its array of bytes
// (`m.buf << page.data`) only read the parameter. So the caller frees the
// temporary argument.
const autofree_param_pointer_compare_append_source = "module main

struct Page {
	data []u8
}

struct Mem {
mut:
	total int
	last  voidptr
	buf   []u8
}

fn (mut m Mem) compare(page Page) {
	if page.data.data == m.last {
		m.total++
	}
	m.total += page.data.len
}

fn (mut m Mem) append(page Page) {
	m.buf << page.data
}

fn new_page(n int) Page {
	return Page{
		data: []u8{len: n + 1}
	}
}

fn compared(mut m Mem, i int) {
	m.compare(new_page(i))
}

fn appended(mut m Mem, i int) {
	m.append(new_page(i))
	m.buf.clear()
}

fn main() {
	mut m := Mem{
		buf: []u8{cap: 64}
	}
	eprintln('BEGIN compare')
	for i in 0 .. 3 {
		compared(mut m, i)
	}
	eprintln('END compare')
	eprintln('BEGIN append')
	for i in 0 .. 3 {
		appended(mut m, i)
	}
	eprintln('END append')
	println(if m.total == 6 { 'ok' } else { m.total.str() })
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_param_pointer_compare_append() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_pointer_compare_append_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_pointer_compare_append_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['compare', 'append'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
