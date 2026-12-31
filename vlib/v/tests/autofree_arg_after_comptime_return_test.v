import os

// With -autofree, the caller frees a string argument when the function returns a copy of it in a
// `$if` block, and only the code after that block, which never runs, returns the argument.
const autofree_arg_after_comptime_return_source = "import os

struct Value {
	text string
	size int
}

fn own(s string) string {
	\$if autofree {
		return s.clone()
	}
	return s
}

fn new_value(s string) Value {
	return Value{
		text: own(s)
		size: s.len
	}
}

fn main() {
	n := os.args.len + 5
	mut total := 0
	eprintln('BEGIN direct')
	for i in 0 .. 3 {
		s := own('a'.repeat(n + i))
		total += s.len
	}
	eprintln('END direct')
	eprintln('BEGIN value')
	for i in 0 .. 3 {
		v := new_value('b'.repeat(n + i))
		assert v.text[0] == `b`
		total += v.size
	}
	eprintln('END value')
	assert total > 0
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_arg_after_comptime_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_arg_after_comptime_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_arg_after_comptime_return_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['direct', 'value'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
