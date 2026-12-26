import os

// With -autofree, a call of a parameter or a local that holds a function was treated as a call of
// a declared function with the same name. So a borrowed string that it returned was freed.
const autofree_shadowed_fn_value_source = "struct User {
	name string
}

fn fresh(u &User) string {
	return 'fresh \${u.name}'
}

fn borrowed(u &User) string {
	return unsafe { u.name }
}

fn pick_branch(fresh fn (&User) string, u &User, k int) string {
	return if k == 0 { fresh(u) } else { '' }
}

fn pick_local(fresh fn (&User) string, u &User) string {
	s := fresh(u)
	return s
}

fn pick_direct(fresh fn (&User) string, u &User) string {
	return fresh(u)
}

fn pick_conditional(fresh fn (&User) string, u &User, k int) string {
	s := if k == 0 { fresh(u) } else { '' }
	return s
}

fn pick_loop(u &User) string {
	for fresh in [borrowed] {
		s := fresh(u)
		return s
	}
	return ''
}

fn alias(u &User) string {
	f := fresh
	return f(u)
}

fn main() {
	u := &User{
		name: 'user-xxxxxxxxxxxxxxx \${arguments().len}'
	}
	eprintln('KEPT 0x\${voidptr(u.name.str)}')
	mut total := 0
	eprintln('BEGIN calls')
	for _ in 0 .. 3 {
		a := pick_branch(borrowed, u, 0)
		b := pick_local(borrowed, u)
		c := pick_direct(borrowed, u)
		d := pick_conditional(borrowed, u, 0)
		e := pick_loop(u)
		total += a.len + b.len + c.len + d.len + e.len
	}
	eprintln('END calls')
	assert total == 15 * u.name.len
	for _ in 0 .. 3 {
		s := alias(u)
		assert s == 'fresh ' + u.name
	}
	assert u.name.starts_with('user-xxxxxxxxxxxxxxx ')
	println('ok')
}
"

fn test_autofree_shadowed_fn_value_keeps_borrowed_string() {
	root := os.join_path(os.vtmp_dir(), 'autofree_shadowed_fn_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_shadowed_fn_value_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		calls := out.output.all_after('BEGIN calls').all_before('END calls')
		kept := out.output.all_after('KEPT ').all_before('\n')
		assert !calls.contains('free ptr: ${kept}'), '${jobs}: ${out.output}'
	}
}
