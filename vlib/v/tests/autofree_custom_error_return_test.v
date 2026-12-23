import os

// With -autofree, a `!T` function whose error return is a call of a function that returns
// `IError` still returns a new value, so `f()!.method()` frees it.
const autofree_custom_error_return_source = "module main

struct Ident {
	schema string
	entity string
}

fn (e Ident) plain() string {
	return e.schema + '.' + e.entity
}

struct BadName {
	Error
	name string
}

fn (e BadName) msg() string {
	return 'bad name: \${e.name}'
}

fn bad_name(name string) IError {
	return BadName{
		name: name
	}
}

fn new_ident(n int) !Ident {
	if n > 100 {
		return bad_name('x'.repeat(n))
	}
	return Ident{'s'.repeat(n), 'e'.repeat(n)}
}

fn run() ! {
	eprintln('BEGIN ident')
	for i in 1 .. 4 {
		s := new_ident(i)!.plain()
		ok := s.len == 2 * i + 1
		assert ok
	}
	eprintln('END ident')
}

fn main() {
	run() or { panic(err) }
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_custom_error_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_error_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_error_return_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['ident'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
