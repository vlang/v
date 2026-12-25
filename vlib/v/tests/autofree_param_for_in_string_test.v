import os

// With -autofree, a loop `for c in s` or `for i, c in s` over the bytes of a
// string parameter only reads the parameter. So the caller frees its argument.
const autofree_param_for_in_string_source = "module main

fn digit_count(x string) int {
	mut n := 0
	for c in x {
		if c >= `0` && c <= `9` {
			n++
		}
	}
	return n
}

fn digit_positions(x string) int {
	mut n := 0
	for i, c in x {
		if c >= `0` && c <= `9` {
			n += i
		}
	}
	return n
}

fn main() {
	mut total := 0
	eprintln('BEGIN value')
	for i in 0 .. 3 {
		total += digit_count('1a'.repeat(i + 1))
	}
	eprintln('END value')
	eprintln('BEGIN index')
	for i in 0 .. 3 {
		total += digit_positions('1a'.repeat(i + 1))
	}
	eprintln('END index')
	println(if total == 14 { 'ok' } else { total.str() })
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_param_for_in_string() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_for_in_string_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_for_in_string_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['value', 'index'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
