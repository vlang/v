import os

// With -autofree, a function that returns a local which only ever holds new strings,
// such as `s = '${s} ${n}'` or `s += 'x'`, returns new storage. The caller must free
// it, even when the caller is checked first. A string that a parameter or another
// owner also holds must not be freed twice. `return unsafe { s }` moves the local to the
// caller, as `return s` does.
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
	eprintln('BEGIN unsafe_return')
	for i in 0 .. 4 {
		p := 'p\${i}'
		a := unsafe_reassigned(i)
		b := unsafe_single(i)
		c := unsafe_param_copy(p)
		d := unsafe_block_return(i)
		e, f := unsafe_twice(i)
		other := 'k\${i}!'
		assert a == 'z\${i}y'
		assert b == 'w\${i}'
		assert c == 'p\${i}'
		assert d == 'v\${i}x'
		assert e == 't\${i}'
		assert f == 't\${i}'
		assert p == 'p\${i}'
		assert other == 'k\${i}!'
	}
	eprintln('END unsafe_return')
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

fn unsafe_reassigned(n int) string {
	mut s := 'z\${n}'
	s += 'y'
	return unsafe { s }
}

fn unsafe_single(n int) string {
	s := 'w\${n}'
	return unsafe { s }
}

fn unsafe_param_copy(p string) string {
	mut s := p
	return unsafe { s }
}

fn unsafe_block_return(n int) string {
	mut s := 'v\${n}'
	s += 'x'
	unsafe {
		return s
	}
}

fn unsafe_twice(n int) (string, string) {
	s := 't\${n}'
	return unsafe { s }, s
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
		for name in ['param', 'kept', 'unsafe_return'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert r.count('free ptr:') <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
