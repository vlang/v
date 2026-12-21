import os

// With -autofree, `list.map(it.clone())` calls the `clone()` method of the element type once.
// A second call on the result could only copy the copy, and the first copy leaked.
const autofree_map_own_clone_once_source = "module main

struct Val {
	name string
	n    int
}

fn (v Val) clone() Val {
	\$if autofree {
		return Val{v.name.clone(), v.n}
	}
	return v
}

struct Row {
	vals []Val
}

fn copy_all(vals []Val) []Val {
	return vals.map(it.clone())
}

fn run(l string) {
	row := Row{[Val{l.repeat(2), 1}, Val{l.repeat(3), 2}]}
	eprintln('BEGIN map')
	for _ in 0 .. 2 {
		copies := copy_all(row.vals)
		more := row.vals.map(it.clone())
		assert copies.len == 2 && more.len == 2
	}
	eprintln('END map')
	copies := row.vals.map(it.clone())
	churn := ['q'.repeat(6), 'r'.repeat(9)]
	assert copies[0].name == 'abcabc' && copies[1].name == 'abcabcabc' && copies[1].n == 2
	assert row.vals[0].name == 'abcabc' && row.vals[1].name == 'abcabcabc' && churn.len == 2
}

fn main() {
	run('abc')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_map_own_clone_once() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_own_clone_once_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_own_clone_once_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['map'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
