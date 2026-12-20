import os

// `m[k] or { unsafe { nil } }` assigns the value of the `unsafe` block. A statement
// block for it does not assign the value, and it takes the drops of a source scope,
// such as the `if` after it.
const autofree_map_or_unsafe_value_source = "module main

struct Res {
	n int
}

fn lookup(m map[string]&Res, k string, show bool) int {
	r := m[k] or { unsafe { nil } }
	if show {
		println('found')
	}
	mut n := 0
	if r != unsafe { nil } {
		label := 'a'.repeat(r.n)
		n = label.len
	}
	return n
}

fn fallback(m map[string]&Res, k string, other &Res) &Res {
	return m[k] or { unsafe { other } }
}

fn main() {
	m := {
		'a': &Res{2}
	}
	other := &Res{7}
	assert fallback(m, 'b', other).n == 7
	eprintln('BEGIN lookup')
	for _ in 0 .. 3 {
		assert lookup(m, 'a', false) == 2
		assert lookup(m, 'b', false) == 0
	}
	eprintln('END lookup')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_map_or_assigns_unsafe_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_or_unsafe_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_or_unsafe_value_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['lookup'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
