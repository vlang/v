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

// A callee can keep the parameter in a call below a selector, or in an index
// expression. Then the caller must not free the argument.
const autofree_param_kept_in_projection_source = "module main

struct Page {
	data []u8
	rows [][]u8
}

struct Info {
	n   int
	ptr voidptr
}

struct Mem {
mut:
	p     &u8 = unsafe { nil }
	last  voidptr
	total int
	buf   []u8
}

fn (mut m Mem) stash(page Page) Info {
	m.p = page.data.data
	return Info{
		n: 1
	}
}

fn (mut m Mem) stash_index(page Page) int {
	m.p = page.data.data
	return 1
}

fn (mut m Mem) below_int_field(page Page) {
	if m.stash(page).n == 7 {
		m.total++
	}
}

fn (mut m Mem) below_pointer_field(page Page) {
	if m.stash(page).ptr == m.last {
		m.total++
	}
}

fn (mut m Mem) in_index(page Page) {
	tab := [1, 2]
	if tab[m.stash_index(page)] == 1 {
		m.total++
	}
}

fn (mut m Mem) in_appended_index(page Page) {
	m.buf << page.rows[m.stash_index(page)]
}

fn new_page(n int) Page {
	return Page{
		data: []u8{len: 5000 + n, init: 6}
		rows: [[u8(1)], [u8(2)]]
	}
}

fn call_int_field(mut m Mem, i int) {
	m.below_int_field(new_page(i))
}

fn call_pointer_field(mut m Mem, i int) {
	m.below_pointer_field(new_page(i))
}

fn call_index(mut m Mem, i int) {
	m.in_index(new_page(i))
}

fn call_appended_index(mut m Mem, i int) {
	m.in_appended_index(new_page(i))
}

fn check(name string, m &Mem) {
	eprintln('KEPT \${name} \${voidptr(m.p)} \${unsafe { m.p[20] }}')
}

fn main() {
	mut m := Mem{}
	for i in 0 .. 3 {
		call_int_field(mut m, i)
		check('int_field', m)
		call_pointer_field(mut m, i)
		check('pointer_field', m)
		call_index(mut m, i)
		check('index', m)
		call_appended_index(mut m, i)
		check('appended_index', m)
	}
	println('ok')
}
"

fn test_autofree_param_kept_in_projection() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_kept_in_projection_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_kept_in_projection_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.split_into_lines()
		freed := lines.filter(it.contains('free ptr:')).map(it.all_after('free ptr:').trim_space().trim_string_left('0x').to_lower())
		for name in ['int_field', 'pointer_field', 'index', 'appended_index'] {
			kept := lines.filter(it.starts_with('KEPT ${name} '))
			assert kept.len == 3, '${jobs} ${name}: ${out.output}'
			for line in kept {
				fields := line.split(' ')
				assert fields[3] == '6', '${jobs}: ${line}'
				assert fields[2].trim_string_left('0x').to_lower() !in freed, '${jobs}: ${line}'
			}
		}
	}
}
