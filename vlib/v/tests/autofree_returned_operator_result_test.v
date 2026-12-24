import os

// With -autofree, a function that returns the result of a struct operator that makes a new
// value (directly, or through a local) returns a new value, so a caller frees it after
// using it as an argument. An operator that returns one of its operands does not.
const autofree_returned_operator_result_source = "module main

import math.big

struct Name {
	s string
}

fn (a Name) + (b Name) Name {
	return Name{a.s + b.s}
}

fn (a Name) - (b Name) Name {
	return a
}

fn pow10(n int) big.Integer {
	if n == 0 {
		return big.integer_from_int(1)
	}
	half := pow10(n - 1)
	ten := big.integer_from_int(10)
	product := half * ten
	return product
}

fn times10(n int) big.Integer {
	x := big.integer_from_int(n)
	ten := big.integer_from_int(10)
	return x * ten
}

fn joined(a Name, b Name) Name {
	return a + b
}

fn first(a Name, b Name) Name {
	return a - b
}

fn main() {
	a := big.integer_from_int(-12345)
	mut total := 0
	eprintln('BEGIN local')
	for _ in 0 .. 3 {
		m := a.abs() * pow10(2)
		total += m.str().len
	}
	eprintln('END local')
	eprintln('BEGIN direct')
	for i in 0 .. 3 {
		m := a.abs() * times10(i + 1)
		total += m.str().len
	}
	eprintln('END direct')
	eprintln('BEGIN user')
	x := Name{'ab'.repeat(2)}
	for _ in 0 .. 3 {
		n := joined(x, Name{'cd'.repeat(2)})
		total += n.s.len
	}
	eprintln('END user')
	eprintln('BEGIN shared')
	for _ in 0 .. 3 {
		n := first(x, x)
		total += n.s.len
	}
	eprintln('END shared')
	assert x.s == 'abab'
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_operator_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_operator_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_operator_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'direct', 'user', 'shared'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
