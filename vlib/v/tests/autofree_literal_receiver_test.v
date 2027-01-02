import os

// `['a', f()].join('.')` frees the array literal and the new strings in it.
const autofree_literal_receiver_source = "fn text(n int) string {
	return 't\${n}'
}

fn returned(n int) string {
	return ['a', n.str()].join('.')
}

fn joined(n int) {
	x := returned(n)
	assert x == 'a.\${n}'
	y := [text(n), text(n + 1)].join('-')
	assert y == 't\${n}-t\${n + 1}'
	z := ['b', text(n)].join_lines()
	assert z == 'b\nt\${n}'
}

fn main() {
	for n in 0 .. 3 {
		eprintln('BEGIN joined')
		joined(n)
		eprintln('END joined')
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_literal_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_literal_receiver_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_literal_receiver_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['joined'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
