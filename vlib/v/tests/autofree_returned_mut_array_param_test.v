import os

// With -autofree, a function that returns its `mut` array parameter returns a clone of
// it, so the caller owns the result, and frees it, also after appending it to an array.
const autofree_returned_mut_array_param_source = "module main

struct Row {
	id string
}

fn finish(mut rows []Row) ![]Row {
	if rows.len == 0 {
		return error('no rows')
	}
	return rows
}

fn finish_plain(mut rows []Row) []Row {
	return rows
}

fn append_result() ![]Row {
	mut out := []Row{}
	for i in 0 .. 3 {
		mut m := [Row{'b'.repeat(i + 2)}]
		out << finish(mut m)!
		// The argument is still intact after the call.
		if m[0].id.len != i + 2 || m[0].id[0] != `b` {
			panic('the argument changed')
		}
	}
	return out
}

fn local_result() ![]Row {
	mut out := []Row{}
	for i in 0 .. 3 {
		mut m := [Row{'c'.repeat(i + 2)}]
		x := finish(mut m)!
		out << x
	}
	return out
}

fn append_plain() []Row {
	mut out := []Row{}
	for i in 0 .. 3 {
		mut m := [Row{'d'.repeat(i + 2)}]
		out << finish_plain(mut m)
	}
	return out
}

fn total(rows []Row) int {
	mut n := 0
	for row in rows {
		n += row.id.len
	}
	return n
}

fn run_append() int {
	rows := append_result() or { return 0 }
	return total(rows)
}

fn run_local() int {
	rows := local_result() or { return 0 }
	return total(rows)
}

fn run_plain() int {
	rows := append_plain()
	return total(rows)
}

fn main() {
	mut n := 0
	eprintln('BEGIN append')
	n += run_append()
	eprintln('END append')
	eprintln('BEGIN local')
	n += run_local()
	eprintln('END local')
	eprintln('BEGIN plain')
	n += run_plain()
	eprintln('END plain')
	assert n == 27
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_mut_array_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_mut_array_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_mut_array_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['append', 'local', 'plain'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
