import os

// A stored one-part interpolation of a string is a copy, which is freed.
const autofree_stored_single_interpolation_source = "struct User {
	name string
}

fn duplicate(s string) string {
	return '\${s}'
}

fn copy_or_same(s string, n int) string {
	if n > 0 {
		return '\${s}'
	}
	return s
}

fn declared(n int) {
	s := 'text \${n}'
	x := '\${s}'
	assert x == s
}

fn field(n int) {
	u := User{'text \${n}'}
	x := '\${u.name}'
	assert x == u.name
}

fn assigned(n int) {
	s := 'text \${n}'
	mut x := ''
	x = '\${s}'
	assert x == s
}

fn returned(n int) {
	s := 'text \${n}'
	x := duplicate(s)
	assert x == s
}

fn mixed(n int) {
	s := 'text \${n}'
	x := copy_or_same(s, n)
	assert x == s
}

fn main() {
	for n in 0 .. 3 {
		eprintln('BEGIN declared')
		declared(n)
		eprintln('END declared')
		eprintln('BEGIN field')
		field(n)
		eprintln('END field')
		eprintln('BEGIN assigned')
		assigned(n)
		eprintln('END assigned')
		eprintln('BEGIN returned')
		returned(n)
		eprintln('END returned')
		eprintln('BEGIN mixed')
		mixed(n)
		eprintln('END mixed')
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_stored_single_interpolation() {
	root := os.join_path(os.vtmp_dir(), 'autofree_stored_single_interpolation_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_stored_single_interpolation_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['declared', 'field', 'assigned', 'returned', 'mixed'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
