import os

// `s := f() or { continue }` frees the new string that is in the result of `f`.
const autofree_option_string_or_exit_source = "fn plain(n int) string {
	return 'k'.repeat(n + 1)
}

fn interpolation(n int) ?string {
	if n == 2 {
		return none
	}
	return '<\${plain(n)} asc>'
}

fn concat(n int) ?string {
	return '<' + plain(n)
}

fn length(n int) {
	for _ in 0 .. 2 {
		s := interpolation(n) or { continue }
		assert s.len == n + 7
	}
}

fn total(n int) int {
	s := concat(n) or { return 0 }
	return s.len
}

fn replaced(n int) {
	for _ in 0 .. 2 {
		mut s := interpolation(n) or { break }
		s += '!'
		assert s.ends_with('asc>!')
	}
}

// The caller owns a returned string.
fn returned(n int) ?string {
	s := interpolation(n) or { return none }
	return s
}

fn main() {
	mut kept := []string{}
	for n in 0 .. 4 {
		eprintln('BEGIN length')
		length(n)
		eprintln('END length')
		eprintln('BEGIN total')
		x := total(n)
		eprintln('END total')
		assert x == n + 2
		eprintln('BEGIN replaced')
		replaced(n)
		eprintln('END replaced')
		s := interpolation(n) or { continue }
		kept << s
		assert returned(n) or { '' } == s
	}
	assert kept == ['<k asc>', '<kk asc>', '<kkkk asc>']
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_option_string_or_exit() {
	root := os.join_path(os.vtmp_dir(), 'autofree_option_string_or_exit_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_option_string_or_exit_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['length', 'total', 'replaced'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
