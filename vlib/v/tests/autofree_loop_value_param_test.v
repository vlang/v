import os

// With -autofree, a new array that is an argument is freed when the callee only reads it
// in a loop `for x in param`, which has no index variable.
const autofree_loop_value_param_source = "module main

fn sizes(x []string) ![]int {
	mut out := []int{cap: x.len}
	for v in x {
		if v == '' {
			return error('empty')
		}
		out << v.len
	}
	return out
}

fn numbers(n int) []int {
	return [n, n + 1]
}

fn names(n int) []string {
	return ['a\${n}', 'b\${n}']
}

fn all_equal(c []int, n int) bool {
	for x in c {
		if x != n {
			return false
		}
	}
	return true
}

fn sum(c []int) int {
	mut total := 0
	for x in c {
		total += x
	}
	return total
}

fn has(c []string, name string) bool {
	for x in c {
		if x == name {
			return true
		}
	}
	return false
}

// The callee returns an element, so the array is not freed after the call.
fn last(c []string) string {
	mut found := ''
	for x in c {
		found = x
	}
	return found
}

struct Val {
	s string
	n int
}

struct Data {
	keys []string
	vals []Val
}

fn from_map(m map[string]Val) Data {
	mut keys := []string{}
	mut vals := []Val{}
	for k, v in m {
		keys << k
		vals << v
	}
	return Data{keys, vals}
}

fn new_vals(n int) []Val {
	return [Val{n.str(), n}]
}

fn kept_vals(row []Val) []Val {
	mut kept := []Val{cap: row.len}
	for v in row {
		if v.n > 0 {
			kept << Val{v.s.clone(), v.n}
		}
	}
	return kept
}

fn run(n int) ! {
	a := ['x\${n}']
	eprintln('BEGIN result')
	for _ in 0 .. 2 {
		same := all_equal(sizes(a)!, 2)
		assert same
	}
	eprintln('END result')
	eprintln('BEGIN sum')
	for _ in 0 .. 2 {
		total := sum(numbers(n))
		assert total == 7
	}
	eprintln('END sum')
	eprintln('BEGIN strings')
	for _ in 0 .. 2 {
		found := has(names(n), 'b3')
		assert found
	}
	eprintln('END strings')
	eprintln('BEGIN map')
	for _ in 0 .. 2 {
		value := Val{n.str(), n}
		data := from_map({
			'a': value
			'b': value
		})
		assert data.keys == ['a', 'b'] && data.vals[1].s == '3' && value.s == '3'
	}
	eprintln('END map')
	eprintln('BEGIN structs')
	for _ in 0 .. 2 {
		r := kept_vals(new_vals(n))
		assert r[0].s == '3'
	}
	eprintln('END structs')
	z := last(names(n))
	churn := ['q'.repeat(2), 'r'.repeat(2)]
	assert z == 'b3' && churn.len == 2
}

fn main() {
	run(3)!
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_loop_value_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_loop_value_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_loop_value_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['result', 'sum', 'strings', 'map', 'structs'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
