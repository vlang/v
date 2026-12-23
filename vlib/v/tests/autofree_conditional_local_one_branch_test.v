import os

// With -autofree, `right := if c { left } else { f() }` gives right a copy of the local
// left, because left still owns its value when another branch runs. left is freed too.
// The `or` block of a map index and a branch that yields `unsafe { left }` do the same.
const autofree_conditional_local_one_branch_source = "module main

struct Val {
	s string
}

fn (v Val) clone() Val {
	return Val{v.s.clone()}
}

@[unsafe]
fn (v &Val) free() {
	unsafe { v.s.free() }
}

struct Holder {
	m map[string]string
}

type Text = int | string

fn get(n int) !Val {
	if n > 100 {
		return error('big')
	}
	return Val{'x'.repeat(n)}
}

fn op(unary bool, n int) !int {
	left := get(n)!
	right := if unary { left } else { get(n + 1)! }
	return left.s.len + right.s.len
}

fn pick(k int, n int) string {
	a := 'a'.repeat(n)
	b := 'b'.repeat(n)
	c := match k {
		0 { a }
		1 { b }
		else { 'c'.repeat(n) }
	}
	return c + a
}

fn same(c bool, n int) int {
	left := get(n) or { Val{} }
	right := if c { left } else { left }
	return right.s.len
}

fn or_decl(m map[string]string, k string) int {
	d := 'd'.repeat(5)
	x := m[k] or { d }
	y := m[k] or { unsafe { d } }
	z := m[k] or {
		assert d.len == 5
		d
	}
	return x.len + y.len + z.len + d.len
}

fn or_assign(m map[string]string, k string) string {
	d := 'd'.repeat(5)
	mut x := 'x'.repeat(2)
	x = m[k] or { d }
	return x + d
}

fn or_return(m map[string]string, k string) string {
	d := 'd'.repeat(5)
	return m[k] or { d }
}

fn or_struct(h Holder, vals map[string]Val, k string) int {
	d := Val{'d'.repeat(5)}
	e := 'e'.repeat(4)
	x := vals[k] or { d }
	y := h.m[k] or { e }
	return x.s.len + y.len + d.s.len + e.len
}

fn or_array(m map[string][]string, k string) int {
	d := ['d'.repeat(5), 'd'.repeat(6)]
	x := m[k] or { d }
	return x.len * 100 + x[0].len + d[1].len
}

fn unsafe_if(c bool) int {
	d := 'd'.repeat(5)
	x := if c { unsafe { d } } else { 'x'.repeat(2) }
	return x.len + d.len
}

fn unsafe_match(k int) int {
	d := 'd'.repeat(5)
	mut x := 'x'.repeat(1)
	x = match k {
		0 { unsafe { d } }
		else { 'x'.repeat(2) }
	}
	return x.len + d.len
}

fn unsafe_return(c bool) string {
	d := 'd'.repeat(5)
	return if c { unsafe { d } } else { 'x'.repeat(2) }
}

fn unsafe_option_return(c bool) ?string {
	d := ?string('d'.repeat(5))
	return if c { unsafe { d } } else { ?string('x'.repeat(2)) }
}

fn unsafe_sum_option_return(c bool) ?Text {
	d := ?Text(Text('d'.repeat(5)))
	return if c { unsafe { d } } else { ?Text(Text('x'.repeat(2))) }
}

fn unsafe_block_local(c bool) int {
	x := if c {
		unsafe {
			t := 't'.repeat(5)
			t
		}
	} else {
		'x'.repeat(2)
	}
	return x.len
}

fn text_len(t Text) int {
	return match t {
		string { t.len }
		int { t }
	}
}

fn run_or() {
	m := {
		'a': 'a'.repeat(3)
	}
	vals := {
		'a': Val{'a'.repeat(3)}
	}
	h := Holder{
		m: {
			'a': 'a'.repeat(3)
		}
	}
	lists := {
		'a': ['a'.repeat(3)]
	}
	eprintln('BEGIN or')
	for _ in 0 .. 2 {
		assert or_decl(m, 'a') == 14 && or_decl(m, 'z') == 20
		a0 := or_assign(m, 'a')
		a1 := or_assign(m, 'z')
		assert a0 == 'aaaddddd' && a1 == 'dddddddddd'
		r0 := or_return(m, 'a')
		r1 := or_return(m, 'z')
		assert r0 == 'aaa' && r1 == 'ddddd'
		assert or_struct(h, vals, 'a') == 15 && or_struct(h, vals, 'z') == 18
		assert or_array(lists, 'a') == 109 && or_array(lists, 'z') == 211
	}
	eprintln('END or')
	assert m['a'] == 'aaa' && lists['a'][0] == 'aaa' && h.m['a'] == 'aaa'
}

fn run_unsafe() {
	eprintln('BEGIN unsafe')
	for _ in 0 .. 2 {
		assert unsafe_if(true) == 10 && unsafe_if(false) == 7
		assert unsafe_match(0) == 10 && unsafe_match(1) == 7
		r0 := unsafe_return(true)
		r1 := unsafe_return(false)
		assert r0 == 'ddddd' && r1 == 'xx'
		assert unsafe_block_local(true) == 5 && unsafe_block_local(false) == 2
	}
	eprintln('END unsafe')
	o0 := unsafe_option_return(true) or { '' }
	o1 := unsafe_option_return(false) or { '' }
	assert o0 == 'ddddd' && o1 == 'xx'
	s0 := unsafe_sum_option_return(true) or { Text(0) }
	s1 := unsafe_sum_option_return(false) or { Text(0) }
	assert text_len(s0) == 5 && text_len(s1) == 2
}

fn run() {
	eprintln('BEGIN branch')
	for _ in 0 .. 2 {
		assert op(false, 2) or { 0 } == 5
		assert op(true, 3) or { 0 } == 6
		p0 := pick(0, 2)
		p1 := pick(1, 2)
		p2 := pick(2, 1)
		assert p0 == 'aaaa' && p1 == 'bbaa' && p2 == 'ca'
		assert same(true, 2) == 2 && same(false, 3) == 3
	}
	eprintln('END branch')
	s := pick(1, 3)
	churn := ['q'.repeat(3), 'r'.repeat(6)]
	assert s == 'bbbaaa' && churn.len == 2
}

fn main() {
	run()
	run_or()
	run_unsafe()
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_conditional_local_one_branch() {
	root := os.join_path(os.vtmp_dir(), 'autofree_conditional_local_one_branch_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_conditional_local_one_branch_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['branch', 'or', 'unsafe'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
