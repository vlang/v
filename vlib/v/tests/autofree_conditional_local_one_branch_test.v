import os

// With -autofree, `right := if c { left } else { f() }` gives right a copy of the local
// left, because left still owns its value when another branch runs. left is freed too.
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
		for name in ['branch'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
