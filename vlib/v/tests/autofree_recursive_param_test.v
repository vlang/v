import os

// With -autofree, a temporary argument is freed after the call, also when the callee is
// recursive and passes the parameter to itself, or to a function that calls it back.
const autofree_recursive_param_source = "module main

struct Keeper {
mut:
	s string
}

fn count_down(name string, n int) int {
	if n == 0 {
		return name.len
	}
	return count_down(name, n - 1)
}

fn check(name string, n int) !int {
	if n > 5 {
		return error('bad ' + name)
	}
	if n == 0 {
		return n
	}
	return check(name, n - 1)!
}

fn is_even(s string, n int) bool {
	if n == 0 {
		return s.len == 6
	}
	return is_odd(s, n - 1)
}

fn is_odd(s string, n int) bool {
	if n == 0 {
		return false
	}
	return is_even(s, n - 1)
}

fn last(s string, n int) string {
	if n == 0 {
		return s
	}
	return last(s, n - 1)
}

fn (mut k Keeper) keep(s string, n int) {
	if n == 0 {
		k.s = s
		return
	}
	k.keep(s, n - 1)
}

fn main() {
	n := 3
	// These callees keep or return the argument, so the values must stay valid.
	mut k := Keeper{}
	k.keep('item \${n}', 2)
	kept := last('last \${n}', 2)
	churn := 'z\${n}'.repeat(3)
	assert k.s == 'item 3' && kept == 'last 3' && churn == 'z3z3z3'
	eprintln('BEGIN self')
	for _ in 0 .. 2 {
		assert count_down('item \${n}', n) == 6
	}
	eprintln('END self')
	eprintln('BEGIN result')
	for _ in 0 .. 2 {
		assert check('item \${n}', n) or { 9 } == 0
	}
	eprintln('END result')
	eprintln('BEGIN mutual')
	for _ in 0 .. 2 {
		assert is_even('item \${n}', 4)
	}
	eprintln('END mutual')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_recursive_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_recursive_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_recursive_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['self', 'result', 'mutual'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
