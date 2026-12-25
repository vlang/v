import os

// With -autofree, builtin string methods such as `starts_with`, `contains` and `compare`
// only read their string arguments. So a new string that is an argument of one
// of them, directly or through a function that passes its parameter to one, is
// freed after the call.
const autofree_builtin_string_reader_arg_source = "module main

fn has_code(code string, name string) bool {
	return code.starts_with(name + '-') || code.ends_with('-' + name)
}

fn mentions(p string) int {
	return if 'AB-CD'.contains(p) { 1 } else { 0 }
}

fn order(name string) int {
	return 'M'.compare(name)
}

fn main() {
	mut total := 0
	eprintln('BEGIN direct')
	for i in 0 .. 3 {
		if has_code('AB-x', 'AB'.repeat(i + 1)) {
			total++
		}
	}
	eprintln('END direct')
	eprintln('BEGIN forwarded')
	for i in 0 .. 3 {
		total += mentions('C'.repeat(i + 1) + 'D')
	}
	eprintln('END forwarded')
	eprintln('BEGIN compare')
	for i in 0 .. 3 {
		total += order('A'.repeat(i + 1) + 'x')
	}
	eprintln('END compare')
	println(if total == 5 { 'ok' } else { total.str() })
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_builtin_string_reader_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_builtin_string_reader_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_builtin_string_reader_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['direct', 'forwarded', 'compare'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
