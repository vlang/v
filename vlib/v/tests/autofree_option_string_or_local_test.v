import os

// With -autofree, `s := f() or { ... }` owns s when f returns new `?string` values and the `or`
// block yields a literal, a new string or returns. So s is freed, or moved into an array.
// A `?string` function that returns a borrowed string still keeps it alive.
const autofree_option_string_or_local_source = "module main

fn key(i int) ?string {
	if i < 0 {
		return none
	}
	return 'x\${i}'
}

fn first(a []string) ?string {
	if a.len == 0 {
		return none
	}
	return a[0]
}

fn lengths(n int) int {
	mut total := 0
	for i in 0 .. n {
		part := key(i) or { '' }
		total += part.len
	}
	return total
}

fn joined(n int, text string) string {
	mut parts := []string{cap: n}
	for i in 0 .. n {
		part := key(i) or { return text.clone() }
		parts << part
	}
	return parts.join(', ')
}

fn main() {
	mut total := 0
	t := 'ab'.repeat(2)
	eprintln('BEGIN local')
	for _ in 0 .. 3 {
		total += lengths(3)
	}
	eprintln('END local')
	eprintln('BEGIN append')
	for _ in 0 .. 3 {
		total += joined(3, t).len
	}
	eprintln('END append')
	words := ['cd'.repeat(2), 'ef'.repeat(2)]
	eprintln('BEGIN borrowed')
	for _ in 0 .. 3 {
		w := first(words) or { '' }
		total += w.len
	}
	eprintln('END borrowed')
	assert words[0] == 'cdcd'
	assert total == 60
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_option_string_or_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_option_string_or_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_option_string_or_local_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'append', 'borrowed'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
