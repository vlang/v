import os

// With -autofree, a function that returns a local which only ever holds new strings,
// such as `s = '${s} ${n}'` or `s += 'x'`, returns new storage. The caller must free
// it, even when the caller is checked first. A string that a parameter or another
// owner also holds must not be freed twice.
const autofree_returned_reassigned_local_source = "struct Keep {
mut:
	last string
}

fn main() {
	mut n := 0
	eprintln('BEGIN interpolated')
	for i in 0 .. 4 {
		s := interpolated(i)
		n += s.len
	}
	eprintln('END interpolated')
	eprintln('BEGIN added')
	for i in 0 .. 4 {
		s := added(i)
		n += s.len
	}
	eprintln('END added')
	eprintln('BEGIN looped')
	for i in 0 .. 4 {
		s := looped(i)
		n += s.len
	}
	eprintln('END looped')
	eprintln('BEGIN fallback')
	for i in 0 .. 4 {
		s := fallback('text', i)
		n += s.len
	}
	eprintln('END fallback')
	eprintln('BEGIN param')
	for i in 0 .. 4 {
		p := 'p'.repeat(i + 1)
		s := param(p, i)
		n += s.len
		assert p == 'p'.repeat(i + 1)
	}
	eprintln('END param')
	eprintln('BEGIN kept')
	for i in 0 .. 4 {
		mut k := Keep{}
		s := kept(mut k, i)
		n += s.len
		assert k.last == 'a\${i} b'
	}
	eprintln('END kept')
	assert n == 82
	println('ok')
}

fn interpolated(n int) string {
	mut s := 'a'
	if n > 0 {
		s = '\${s} \${n}'
	}
	return s
}

fn added(n int) string {
	mut s := 'a\${n}'
	s += 'x'
	return s
}

fn looped(n int) string {
	mut s := 'a\${n}'
	for i in 0 .. n {
		s = '\${s} \${i}'
	}
	return s
}

fn number(n int) ?int {
	if n > 2 {
		return none
	}
	return n
}

fn fallback(text string, n int) string {
	i := number(n) or { return text.clone() }
	mut s := 'a'
	s = '\${s} \${i}'
	return s
}

fn param(p string, n int) string {
	mut s := 'a\${n}'
	if n > 1 {
		s = p
	}
	return s
}

fn kept(mut k Keep, n int) string {
	mut s := 'a\${n}'
	s = '\${s} b'
	k.last = s
	return s
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_reassigned_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_reassigned_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_reassigned_local_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['interpolated', 'added', 'looped', 'fallback'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
		for name in ['param', 'kept'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert r.count('free ptr:') <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
