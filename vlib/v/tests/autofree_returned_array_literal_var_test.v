import os

// With -autofree, an array literal gets its own copy of each variable that it names,
// directly or as the value of an `if`. A function that returns such a literal, or a
// local built from one, returns a new array that its callers own and free.
const autofree_returned_array_literal_var_source = "module main

struct Val {
	s string
}

fn new_val(s string) Val {
	return Val{s.clone()}
}

fn with_local(n string) []Val {
	none_val := new_val('')
	return [new_val(n), none_val, none_val]
}

fn with_param(n string, p Val) []Val {
	return [new_val(n), p]
}

fn with_branch(n string) []Val {
	none_val := new_val('')
	mut row := [new_val(n), if n == '' { none_val } else { new_val(n) }]
	row << none_val
	return row
}

fn main() {
	p := new_val('param')
	mut total := 0
	eprintln('BEGIN local')
	for i in 0 .. 3 {
		row := with_local('a'.repeat(i + 1))
		total += row.len
	}
	eprintln('END local')
	eprintln('BEGIN param')
	for i in 0 .. 3 {
		row := with_param('b'.repeat(i + 1), p)
		total += row.len
	}
	eprintln('END param')
	eprintln('BEGIN branch')
	for i in 0 .. 3 {
		row := with_branch('c'.repeat(i))
		total += row.len
	}
	eprintln('END branch')
	assert p.s == 'param'
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_array_literal_var() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_array_literal_var_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_array_literal_var_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'param', 'branch'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
