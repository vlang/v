import os

// With -autofree, a swap of local variables (`a, b = b, a`) cloned each value
// and never freed the old ones. A swap only moves each value to another of the
// variables, so it needs no copy.
const autofree_swap_locals_source = "struct Box {
	name  string
	items []string
}

fn swap_arrays(n int) int {
	mut previous := []int{len: n, init: index}
	mut current := []int{len: n}
	for _ in 0 .. 3 {
		current[0] = previous[0] + 1
		unsafe {
			previous, current = current, previous
		}
	}
	return previous[0] + current.len
}

fn swap_strings(n int) int {
	mut a := 'a'.repeat(n)
	mut b := 'b'.repeat(n + 1)
	for _ in 0 .. 3 {
		a, b = b, a
	}
	return a.len * 10 + b.len
}

fn rotate_structs(n int) int {
	mut x := Box{'x'.repeat(n), ['p'.repeat(n)]}
	mut y := Box{'y'.repeat(n + 1), ['q'.repeat(n)]}
	mut z := Box{'z'.repeat(n + 2), ['r'.repeat(n)]}
	for _ in 0 .. 2 {
		x, y, z = y, z, x
	}
	return x.name.len * 100 + y.name.len * 10 + z.name.len + x.items.len
}

fn main() {
	mut t := 0
	eprintln('BEGIN arrays')
	for i in 0 .. 3 {
		t += swap_arrays(i + 2)
	}
	eprintln('END arrays')
	eprintln('BEGIN strings')
	for i in 0 .. 3 {
		t += swap_strings(i + 2)
	}
	eprintln('END strings')
	eprintln('BEGIN structs')
	for i in 0 .. 3 {
		t += rotate_structs(i + 2)
	}
	eprintln('END structs')
	println(t)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_swap_locals() {
	root := os.join_path(os.vtmp_dir(), 'autofree_swap_locals_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_swap_locals_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['arrays', 'strings', 'structs'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
