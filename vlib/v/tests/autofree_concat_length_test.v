import os

// `(a + b).len` and `(a + b)[i]` free the string that `a + b` makes.
const autofree_concat_length_source = "fn text(n int) string {
	return 'text \${n}'
}

fn returned(a string, b string) int {
	return (a + b).len
}

fn length(n int) {
	a := text(n)
	b := text(n + 1)
	x := (a + b).len
	assert x == 12
	assert returned(a, b) == 12
	assert a == 'text \${n}'
}

fn condition(n int) {
	a := text(n)
	mut found := false
	if (a + '!').len > 6 {
		found = true
	}
	assert found
}

fn element(n int) {
	a := text(n)
	b := text(n)
	c := (a + b)[6]
	assert c == `t`
	d := '\${a}\${b}'[7]
	assert d == `e`
}

fn main() {
	for n in 0 .. 3 {
		eprintln('BEGIN length')
		length(n)
		eprintln('END length')
		eprintln('BEGIN condition')
		condition(n)
		eprintln('END condition')
		eprintln('BEGIN element')
		element(n)
		eprintln('END element')
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_concat_length() {
	root := os.join_path(os.vtmp_dir(), 'autofree_concat_length_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_concat_length_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['length', 'condition', 'element'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
