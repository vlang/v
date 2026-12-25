import os

// With -autofree, a defer with a nested block runs at a return in an `if` branch. The locals of
// that branch are freed once, after the defer, and not in the nested block of the defer too.
const autofree_nested_defer_branch_source = "module main

struct Counter {
mut:
	n int
}

fn join(a string, b string) string { return a + b }

fn opt(l string, ok bool) ?string {
	if ok { return l + 'o' }
	return none
}

fn text(mut c Counter, l string, k int) !string {
	defer { if c.n >= 0 { c.n++ } else { unsafe { c.n-- } } }
	if k == 0 {
		a := l + 'a'
		return join(a, 'y')
	} else if k == 1 {
		b := l + 'b'
		bb := [b + 'c']
		return join(b, bb[0])
	} else if k == 2 {
		e := l + 'e'
		if e.len > 1 {
			f := e + 'f'
			return join(f, e)
		}
		g := e + 'g'
		return join(g, e)
	}
	if v := opt(l, k == 3) {
		h := v + 'h'
		return join(h, v)
	} else {
		i := l + 'i'
		if k == 4 { return join(i, 'I') }
	}
	if k == 5 {
		m := l + 'm'
		return join(m, 'M')
	}
	r := l + 'r'
	if k == 6 {
		s := r + 's'
		return error(s)
	}
	match k {
		7 {
			t := r + 't'
			return join(t, 'T')
		}
		8 {
			u := r + 'u'
			w := opt(u, true) or { return error(u) }
			return join(w, u)
		}
		else {}
	}
	for j in 0 .. 3 {
		x := r + j.str()
		if j == 1 {
			z := x + 'z'
			if k == 9 { return join(z, x) }
		}
	}
	return join(r, 'R')
}

fn function_defer(mut c Counter, l string, k int) string {
	if k > 0 {
		p := l + 'p'
		defer(fn) { if c.n >= 0 { c.n += 2 } }
		if k > 1 {
			q := p + 'q'
			return join(q, p)
		}
		return join(p, 'P')
	}
	o := l + 'o'
	return join(o, 'O')
}

fn main() {
	mut c := Counter{}
	l := 'abc'.repeat(1)
	want := ['abcay', 'abcbabcbc', 'abcefabce', 'abcohabco', 'abciI', 'abcmM', 'ERRabcrs', 'abcrtT',
		'abcruoabcru', 'abcr1zabcr1', 'abcrR']
	for k in 0 .. 11 {
		r := text(mut c, l, k) or { 'ERR' + err.msg() }
		if r != want[k] { println('BAD ' + k.str() + ' ' + r) }
	}
	assert c.n == 11
	assert function_defer(mut c, l, 0) == 'abcoO' && function_defer(mut c, l, 1) == 'abcpP' && function_defer(mut c, l, 2) == 'abcpqabcp'
	assert c.n == 15
	println('ok')
}
"

fn test_autofree_nested_defer_branch() {
	root := os.join_path(os.vtmp_dir(), 'autofree_nested_defer_branch_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_nested_defer_branch_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		// A second free of a string prints a message.
		assert out.output.trim_space() == 'ok', '${jobs}: ${out.output}'
	}
}
