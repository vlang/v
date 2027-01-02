import os

// A string that a function value lends is copied into a struct or an array that is returned.
const autofree_fn_value_borrowed_string_source = "struct User {
	name string
}

struct Out {
	text string
}

struct Reader {
	get fn (&User) string = borrowed
}

fn borrowed(u &User) string {
	return unsafe { u.name }
}

// This reuses storage that was freed by mistake.
fn reuse() {
	other := ['x'.repeat(6), 'y'.repeat(6)]
	assert other.len == 2
}

fn wrap(get fn (&User) string, u &User) Out {
	return Out{
		text: get(u)
	}
}

fn list(get fn (&User) string, u &User) []string {
	return [get(u), get(u)]
}

fn field(r Reader, u &User) Out {
	return Out{
		text: r.get(u)
	}
}

fn direct(get fn (&User) string, u &User) string {
	return get(u)
}

fn use_struct(u &User) {
	o := wrap(borrowed, u)
	assert o.text == 'user 3'
}

fn use_array(u &User) {
	o := list(borrowed, u)
	assert o[0] == 'user 3'
	assert o[1] == 'user 3'
}

fn use_field(u &User) {
	o := field(Reader{}, u)
	assert o.text == 'user 3'
}

fn main() {
	number := 3
	u := &User{
		name: 'user \${number}'
	}
	for _ in 0 .. 3 {
		eprintln('BEGIN struct')
		use_struct(u)
		eprintln('END struct')
		eprintln('BEGIN array')
		use_array(u)
		eprintln('END array')
		eprintln('BEGIN field')
		use_field(u)
		eprintln('END field')
		reuse()
		assert direct(borrowed, u) == 'user 3'
		assert u.name == 'user 3'
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_fn_value_borrowed_string() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fn_value_borrowed_string_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fn_value_borrowed_string_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['struct', 'array', 'field'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
