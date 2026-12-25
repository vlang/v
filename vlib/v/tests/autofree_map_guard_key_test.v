import os

// With -autofree, the key of an `if v := m[key]` guard is freed after the lookup when the key
// expression makes a new string.
const autofree_map_guard_key_source = "import os

fn key(s string) string {
	return s.clone()
}

fn guard(m map[string]int, s string) int {
	if v := m[key(s)] {
		return v
	}
	return 0
}

fn guard_else_if(m map[string]int, s string) int {
	if v := m['z' + s] {
		return v
	} else if w := m[key(s)] {
		return w
	} else {
		return 0
	}
}

fn guard_value(m map[string]int, s string) int {
	x := if v := m[key(s)] { v } else { 7 }
	return x
}

fn guard_return(m map[string]int, s string) int {
	return if v := m[key(s)] { v } else { 7 }
}

fn guard_discard(m map[string]int, s string) int {
	if _ := m[key(s)] {
		return 1
	}
	return 0
}

fn guard_borrowed(m map[string]int, s string) int {
	if v := m[s] {
		return v
	}
	return 0
}

fn main() {
	m := {
		'xx': 3
	}
	mut total := 0
	eprintln('BEGIN guards')
	for _ in 0 .. 3 {
		// Not a constant, because V folds a constant repeat() into a literal.
		s := 'x'.repeat(os.args.len + 1)
		total += guard(m, s)
		total += guard_else_if(m, s)
		total += guard_value(m, s)
		total += guard_return(m, s)
		total += guard_discard(m, s)
		total += guard_borrowed(m, s)
	}
	eprintln('END guards')
	assert total == 48
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_map_guard_key() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_guard_key_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_guard_key_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['guards'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
