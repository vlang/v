import os

// With -autofree, a function that returns a local set from an or-expression, as in
// `s := load(x) or { return '' }` and `return s`, returns a new string. So the caller frees
// the result of `v.text().len`.
const autofree_returned_or_local_source = "module main

struct Val {
	t string
}

fn load(s string) !string {
	if s.len > 100 {
		return error('too long')
	}
	return s.clone()
}

fn (v Val) text() string {
	s := load(v.t) or { return '' }
	return s
}

fn lengths(values []Val) int {
	mut total := 0
	for value in values {
		total += value.text().len
	}
	return total
}

fn main() {
	values := [Val{'ab '.repeat(2)}, Val{'cd '.repeat(2)}]
	eprintln('BEGIN local')
	n := lengths(values)
	eprintln('END local')
	assert n == 12
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_or_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_or_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_or_local_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// `a[i] or { ... }` and `a[i]!` read the element without a copy, so the array still owns it.
// The caller must not free the result of a function that returns such a local.
const autofree_returned_or_element_source = "module main

import os

struct Val {
	a  []string
	aa [][]string
}

fn (v Val) by_fallback() string {
	s := v.a[0] or { '' }
	return s
}

fn by_return(a []string) string {
	s := a[0] or { return 'none' }
	return s
}

fn by_propagation(a []string) !string {
	s := a[0]!
	return s
}

fn by_parens(a []string) string {
	s := (a[0]) or { return 'none' }
	return s
}

fn by_nested(aa [][]string) []string {
	s := aa[0] or { return [] }
	return s
}

fn load(n int) !string {
	if n > 1 {
		return error('too long')
	}
	return 'n'.repeat(n)
}

fn by_borrowed_fallback(a []string, n int) string {
	s := load(n) or { a[0] }
	return s
}

fn by_element_fallback(a []string, n int) string {
	s := load(n) or { a[1] or { '' } }
	return s
}

fn run(n int) ! {
	v := Val{
		a:  ['e'.repeat(n), 'f'.repeat(n)]
		aa: [['g'.repeat(n), 'h'.repeat(n)]]
	}
	for _ in 0 .. 3 {
		mut total := 0
		total += v.by_fallback().len
		total += by_return(v.a).len
		total += by_propagation(v.a)!.len
		total += by_parens(v.a).len
		total += by_nested(v.aa).len
		total += by_borrowed_fallback(v.a, n).len
		total += by_element_fallback(v.a, n).len
		// A freed element would be reused here.
		churn := ['1'.repeat(n), '2'.repeat(n), '3'.repeat(n), '4'.repeat(n)]
		assert churn.len == 4
		println(total - 6 * n)
		println(v.a)
		println(v.aa)
	}
}

fn main() {
	// The length is not known at compile time, so the strings are not literals.
	run(os.args.len + 4) or { panic(err) }
}
"

fn test_autofree_returned_or_element() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_or_element_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_or_element_source) or { panic(err) }
	binary := os.join_path(root, 'main.exe')
	mut expected := []string{}
	for _ in 0 .. 3 {
		expected << ['2', "['eeeee', 'fffff']", "[['ggggg', 'hhhhh']]"]
	}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		build := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-o', binary, source])
		assert build.exit_code == 0, '${jobs}: ${build.output}'
		out := os.exec([binary])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space().split_into_lines() == expected, '${jobs}: ${out.output}'
	}
}
