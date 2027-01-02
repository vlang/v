import os

// The error of `m[key]!` for a missing key is new, so an `or` block frees it.
const autofree_missing_element_error_source = "fn returned(m map[string]int, key string) !int {
	return m[key]!
}

fn local(m map[string]string, key string) !int {
	x := m[key]!
	return x.len
}

fn nested(m map[string]int, key string) !int {
	x := returned(m, key)!
	return x + 1
}

fn element(a []string, i int) !int {
	s := a[i]!
	return s.len
}

fn main() {
	numbers := {
		'a': 1
	}
	texts := {
		'a': 'b'
	}
	list := ['x']
	for _ in 0 .. 3 {
		eprintln('BEGIN miss')
		a := returned(numbers, 'b') or { -1 }
		b := local(texts, 'b') or { -2 }
		c := nested(numbers, 'b') or { -3 }
		d := element(list, 5) or { -4 }
		eprintln('END miss')
		assert [a, b, c, d] == [-1, -2, -3, -4]
		returned(numbers, 'b') or { assert err.msg() == 'map key does not exist' }
		assert returned(numbers, 'a')! == 1
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_missing_element_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_missing_element_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_missing_element_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['miss'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
