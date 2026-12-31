import os

// A local that a defer block assigns to a field is freed or moved at every return of the function.
const autofree_defer_assignment_source = "struct Conn {
mut:
	name string
	last string
}

fn double(text string) string {
	return text.repeat(2)
}

fn step(fail bool) !int {
	if fail {
		return error('failed')
	}
	return 1
}

fn run(mut conn Conn, fail bool, stop bool) !int {
	saved := conn.name
	conn.name = double('t')
	defer {
		conn.name = saved
	}
	first := step(fail)!
	if stop {
		return error('stopped')
	}
	return first + step(false)!
}

fn keep(mut conn Conn, count int) int {
	text := double('k')
	defer {
		conn.last = text
	}
	if count > 1 {
		return text.len + count
	}
	return text.len
}

fn use_run(mut conn Conn) {
	assert run(mut conn, true, false) or { -1 } == -1
	assert conn.name == 'nn'
	assert run(mut conn, false, true) or { -2 } == -2
	assert conn.name == 'nn'
	assert run(mut conn, false, false) or { -3 } == 2
	assert conn.name == 'nn'
}

fn use_keep() {
	mut conn := Conn{}
	assert keep(mut conn, 1) == 2
	assert conn.last == 'kk'
	assert keep(mut conn, 2) == 4
	assert conn.last == 'kk'
}

fn main() {
	mut conn := Conn{ name: double('n') }
	eprintln('BEGIN run')
	use_run(mut conn)
	eprintln('END run')
	eprintln('BEGIN keep')
	use_keep()
	eprintln('END keep')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_defer_assignment() {
	root := os.join_path(os.vtmp_dir(), 'autofree_defer_assignment_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_defer_assignment_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['run', 'keep'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
