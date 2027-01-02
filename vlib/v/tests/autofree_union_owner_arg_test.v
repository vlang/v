import os

// A new value with a union and its own `free()` and `clone()` is freed after a call that copies it.
const autofree_union_owner_arg_source = "union Inner {
mut:
	n i64
	s string
}

struct Val {
	is_text bool
mut:
	v Inner
}

fn new_val(s string) Val {
	return Val{
		is_text: true
		v:       Inner{
			s: s.clone()
		}
	}
}

fn (v Val) clone() Val {
	mut iv := Inner{}
	if v.is_text {
		iv.s = unsafe { v.v.s }.clone()
	} else {
		iv = v.v
	}
	return Val{
		is_text: v.is_text
		v:       iv
	}
}

fn (mut v Val) free() {
	if v.is_text {
		unsafe { v.v.s.free() }
	}
}

fn new_number(n i64) Val {
	return Val{
		v: Inner{
			n: n
		}
	}
}

fn (v Val) text() string {
	return if v.is_text { unsafe { v.v.s }.clone() } else { unsafe { v.v.n }.str() }
}

struct Row {
mut:
	v    Val
	list []Val
}

fn (mut r Row) set(v Val) {
	r.v = v
}

fn (mut r Row) add(v Val) {
	r.list << v
}

fn replace_value(mut row []Val, i int, v Val) {
	unsafe { row[i].free() }
	row[i] = v
}

fn use_replaced(n int) {
	mut row := [new_val('a'.repeat(n)), new_val('b'.repeat(n))]
	replace_value(mut row, 1, new_val('c'.repeat(n)))
	first := row[0].text()
	second := row[1].text()
	assert first == 'aaa' && second == 'ccc'
}

fn use_stored(n int) {
	mut r := Row{
		v: new_number(1)
	}
	r.set(new_val('d'.repeat(n)))
	text := r.v.text()
	assert text == 'ddd'
}

fn use_appended(n int) {
	mut r := Row{
		v: new_number(1)
	}
	for _ in 0 .. 2 {
		r.add(new_val('e'.repeat(n)))
	}
	first := r.list[0].text()
	second := r.list[1].text()
	assert first == 'eee' && second == 'eee'
}

fn use_number(n int) {
	mut r := Row{
		v: new_val('f'.repeat(n))
	}
	r.add(new_number(n))
	text := r.list[0].text()
	old := r.v.text()
	assert text == '3' && old == 'fff'
}

fn main() {
	eprintln('BEGIN replaced')
	use_replaced(3)
	eprintln('END replaced')
	eprintln('BEGIN stored')
	use_stored(3)
	eprintln('END stored')
	eprintln('BEGIN appended')
	use_appended(3)
	eprintln('END appended')
	eprintln('BEGIN number')
	use_number(3)
	eprintln('END number')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_union_owner_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_union_owner_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_union_owner_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['replaced', 'stored', 'appended', 'number'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
