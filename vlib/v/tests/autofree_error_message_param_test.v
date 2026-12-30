import os

// `error(msg)` copies the parameter `msg`, so the caller frees its argument.
const autofree_error_message_param_source = "fn check(msg string, n int) !int {
	if n < 0 {
		return error(msg)
	}
	return n
}

fn check_code(msg string, n int) !int {
	if n < 0 {
		return error_with_code(msg, 3)
	}
	return n
}

fn run(name string, n int) !int {
	x := check('for column \${name}', n)!
	return x
}

fn success(name string, n int) {
	x := run(name, n) or { -1 }
	assert x == n
	y := check_code('for \${name}', n) or { -1 }
	assert y == n
}

fn failure(name string) {
	x := check('for \${name}', -1) or { -2 }
	assert x == -2
	y := check_code('for \${name}', -1) or { -3 }
	assert y == -3
}

fn existing(n int) {
	s := 'text \${n}'
	x := check(s, -1) or {
		assert err.msg() == s
		-2
	}
	assert x == -2
	assert s == 'text \${n}'
}

fn main() {
	for n in 0 .. 3 {
		eprintln('BEGIN success')
		success('name', n)
		eprintln('END success')
		eprintln('BEGIN failure')
		failure('name')
		eprintln('END failure')
		eprintln('BEGIN existing')
		existing(n)
		eprintln('END existing')
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_error_message_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_error_message_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_error_message_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['success', 'failure'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
