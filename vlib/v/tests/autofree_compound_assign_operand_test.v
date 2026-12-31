import os

// With -autofree, the new right operand of a compound assignment with a struct operator
// (`n += f()`, `n *= f()!`) is freed after the operator reads it, like the operand of
// `n + f()`.
const autofree_compound_assign_operand_source = "module main

import math.big

fn try_int(i int) !big.Integer {
	if i < 0 {
		return error('negative')
	}
	return big.integer_from_int(i)
}

fn add_call(i int) int {
	mut n := big.integer_from_i64(1 << 40)
	n += big.integer_from_int(i + 1)
	return n.bit_len()
}

fn add_result(i int) !int {
	mut n := big.integer_from_i64(1 << 40)
	n *= try_int(i + 2)!
	return n.bit_len()
}

fn main() {
	mut total := 0
	eprintln('BEGIN call')
	for i in 0 .. 3 {
		total += add_call(i)
	}
	eprintln('END call')
	eprintln('BEGIN result')
	for i in 0 .. 3 {
		total += add_result(i) or { 0 }
	}
	eprintln('END result')
	assert total == 3 * 41 + 42 + 42 + 43
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_compound_assign_operand() {
	root := os.join_path(os.vtmp_dir(), 'autofree_compound_assign_operand_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_compound_assign_operand_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['call', 'result'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
