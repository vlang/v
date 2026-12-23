import os

// With -autofree, `s := f() or { ... }` owns s when f returns new `?string` values and the `or`
// block yields a literal, a new string or returns. So s is freed, or moved into an array.
// A `?string` function that returns a borrowed string still keeps it alive. A local that is
// appended, reassigned from an `or` block with a borrowed fallback and appended again never
// frees an element that the array owns.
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

fn result_key(i int) !string {
	return key(i) or { return error('no key') }
}

fn reassigned(i int, text string) string {
	mut parts := []string{cap: 4}
	mut s := key(i) or { '' }
	parts << s
	s = key(i - 1) or { text }
	parts << s
	s = key(i + 1) or { '' }
	parts << s
	s = 'w\${i}'
	parts << s
	return parts.join('-')
}

fn result_reassigned(i int, text string) string {
	mut parts := []string{cap: 4}
	mut s := result_key(i) or { text }
	parts << s
	s = result_key(i - 1) or { text }
	parts << s
	s = if i > 5 { text } else { 'n\${i}' }
	parts << s
	s = result_key(i + 1) or { text }
	parts << s
	return parts.join('-')
}

fn early_return(i int, text string) string {
	mut parts := []string{cap: 4}
	mut s := key(i) or { return text }
	parts << s
	s = key(i - 1) or { parts[0] }
	parts << s
	s += text
	parts << s
	s = key(i + 1) or { '' }
	parts << s
	return parts.join('-')
}

fn swapped(i int, text string) string {
	mut parts := []string{cap: 4}
	mut s := key(i) or { '' }
	mut t := key(i + 1) or { '' }
	parts << s
	parts << t
	s, t = key(i - 1) or { text }, key(i + 2) or { text }
	parts << s
	parts << t
	s = key(i + 3) or { '' }
	t = key(i + 4) or { '' }
	return parts.join('-') + s + t
}

fn pair(i int) (string, string) {
	return 'p\${i}', 'q\${i}'
}

fn multi_return(i int) string {
	mut parts := []string{cap: 4}
	mut s := key(i) or { '' }
	mut t := key(i + 1) or { '' }
	parts << s
	parts << t
	s, t = pair(i)
	parts << s
	s, t = pair(i + 1)
	parts << t
	s, t = if i > 0 { 'a\${i}', 'b\${i}' } else { 'c\${i}', 'd\${i}' }
	return parts.join('-') + s + t
}

fn looped(n int, text string) string {
	mut parts := []string{cap: n}
	mut s := ''
	for k in 0 .. n {
		s = key(k - 1) or { text }
		parts << s
	}
	return parts.join('-')
}

fn looped_literal(n int) string {
	mut parts := []string{cap: n}
	mut s := ''
	for k in 0 .. n {
		if k == 1 {
			continue
		}
		s = key(k) or { '' }
		parts << s
	}
	return parts.join('-') + s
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
	eprintln('BEGIN reassigned')
	for i in 0 .. 2 {
		println(reassigned(i, t))
		println(result_reassigned(i + 1, t))
		println(early_return(i, t))
		println(swapped(i, t))
	}
	eprintln('END reassigned')
	eprintln('BEGIN looped')
	println(looped(3, t))
	println(looped_literal(4))
	eprintln('END looped')
	// A local set from a multi-value result is not freed at scope exit, so only the output of
	// this function is checked.
	println(multi_return(0))
	println(multi_return(1))
	assert words[0] == 'cdcd'
	assert total == 60
	println('ok')
}
"

const autofree_option_string_or_local_lines = [
	'x0-abab-x1-w0',
	'x1-x0-n1-x2',
	'x0-x0-x0abab-x1',
	'x0-x1-abab-x2x3x4',
	'x0-x1-p0-q1c0d0',
	'x1-x0-x2-w1',
	'x2-x1-n2-x3',
	'x1-x0-x0abab-x2',
	'x1-x2-x0-x3x4x5',
	'x1-x2-p1-q2a1b1',
	'abab-x0-x1',
	'x0-x2-x3x3',
]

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
		for line in autofree_option_string_or_local_lines {
			assert out.output.contains('${line}\n'), '${line}: ${out.output}'
		}
		for name in ['local', 'append', 'borrowed', 'reassigned', 'looped'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
