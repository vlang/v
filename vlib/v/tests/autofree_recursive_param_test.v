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

// Seven functions that call each other, each of the others three times. Checking every
// path through them would take minutes. `sink` keeps the argument, in the last one only.
fn recursive_group(prefix string, keeps bool) string {
	mut out := ''
	for i in 0 .. 7 {
		out += 'fn ${prefix}${i}(s string, n int) int {\n\tif n <= 0 { return s.len }\n\tmut r := 0\n'
		for _ in 0 .. 3 {
			for j in 0 .. 7 {
				if i != j { out += '\tif n % 7 == ${j} { r += ${prefix}${j}(s, n - 1) }\n' }
			}
		}
		if keeps && i == 6 { out += '\tkeep_in_box(s)\n' }
		out += '\treturn r + s.len\n}\n\n'
	}
	return out
}

// A chain of 12 functions, callers first, that forward the argument without recursion.
fn forwarding_chain() string {
	mut out := ''
	for i in 0 .. 11 {
		out += 'fn chain${i}(s string) int {\n\treturn chain${i + 1}(s)\n}\n\n'
	}
	return out + 'fn chain11(s string) int {\n\treturn s.len\n}\n\n'
}

const autofree_call_graph_main = "@[heap]
struct Box {
mut:
	items []string
}

const box = &Box{}

fn keep_in_box(s string) {
	mut b := unsafe { box }
	b.items << s
}

// The recursive call of `retry_b` is checked while `retry_a` is still in progress, and
// only the end of `retry_a` shows that the argument is kept.
fn retry_top(s string, n int) int {
	return retry_a(s, n) + retry_b(s, n)
}

fn retry_a(s string, n int) int {
	if n <= 0 {
		return 0
	}
	r := retry_b(s, n - 1)
	keep_in_box(s)
	return r
}

fn retry_b(s string, n int) int {
	if n <= 0 {
		return s.len
	}
	return retry_a(s, n - 1)
}

fn main() {
	n := 3
	eprintln('BEGIN chain')
	for _ in 0 .. 2 {
		assert chain0('item \${n}') == 6
	}
	eprintln('END chain')
	eprintln('BEGIN group')
	for _ in 0 .. 2 {
		assert reads0('item \${n}', 2) > 0
	}
	eprintln('END group')
	keeps0('kept \${n}', 8)
	retry_top('kept \${n}', 3)
	retry_b('kept \${n}', 3)
	churn := 'z\${n}'.repeat(3)
	assert churn == 'z3z3z3'
	assert box.items.len > 2
	for item in box.items {
		assert item == 'kept 3'
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn check_freed_regions(label string, code string, names []string) {
	root := os.join_path(os.vtmp_dir(), 'autofree_${label}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, code) or { panic(err) }
	old_jobs := os.getenv_opt('VJOBS')
	defer {
		if jobs := old_jobs { os.setenv('VJOBS', jobs, true) } else { os.unsetenv('VJOBS') }
	}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in names {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_recursive_param() {
	check_freed_regions('recursive_param', autofree_recursive_param_source, ['self', 'result',
		'mutual'])
}

// The proof must stay fast for functions that call each other, must not reuse a result that
// relied on a refuted one, and must follow a chain of calls without recursion.
fn test_autofree_param_through_call_graph() {
	code := 'module main\n\n' + forwarding_chain() + recursive_group('reads', false) +
		recursive_group('keeps', true) + autofree_call_graph_main
	check_freed_regions('param_call_graph', code, ['chain', 'group'])
}
