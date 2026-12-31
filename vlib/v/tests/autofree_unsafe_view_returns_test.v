import os

// With -autofree, a function that returns an `unsafe` view of an argument, or a struct literal
// that holds one, normally lends the result. A local reads the view. A container, a field and
// a returned value free what they hold, so they get a copy. When a second return gives a
// fresh string, the callee copies the view so its caller can release either result.
const autofree_unsafe_view_returns_source = "module main

struct View {
mut:
	s string
}

struct Box {
mut:
	v View
}

struct User {
	n string
}

// The result shares the bytes of `s`.
fn view_of(s string) View {
	return View{
		s: unsafe { tos(s.str, 3) }
	}
}

fn maybe(s string) !View {
	if s.len == 0 {
		return error('empty')
	}
	return View{
		s: unsafe { s }
	}
}

fn name(u User) string {
	return unsafe { u.n }
}

fn wrapped(u User) string {
	return name(u)
}

fn made(k int) string {
	return 'made-\${k}'
}

// One path returns a view, and the other path returns a new string from a local.
fn mixed(u &User, k int) string {
	if k == 0 {
		return unsafe { u.n }
	}
	x := made(k)
	return x
}

fn mixed_if(u &User, k int) string {
	return if k == 0 { made(k) } else if k == 1 { unsafe { tos(u.n.str, 3) } } else { made(k) }
}

fn mixed_match(u &User, k int) string {
	return match k {
		0 { unsafe { tos(u.n.str, 4) } }
		else { made(k) }
	}
}

fn only_views(u &User, b bool) string {
	return if b { unsafe { u.n } } else { unsafe { tos(u.n.str, 3) } }
}

fn fresh_mixed(u &User) int {
	view := only_views(u, true)
	assert view.str == u.n.str
	for i in 0 .. 2 {
		a := mixed_if(u, i)
		b := mixed_match(u, i)
		if i == 0 {
			assert a == 'made-0' && b == 'uuuu'
		} else {
			assert a == 'uuu' && b == 'made-1'
		}
	}
	m := mixed(u, 5)
	assert m == 'made-5'
	return m.len
}

fn size(v View) int {
	return v.s.len
}

fn locals(src string, u &User) int {
	v := view_of(src)
	other := v
	r := maybe(src) or { return 0 }
	n := name(u)
	assert n.str == u.n.str
	m := mixed(u, 0)
	mut total := v.s.len + other.s.len + r.s.len + n.len + m.len
	if g := maybe(src) {
		total += g.s.len
	}
	return total
}

fn changed(src string, u &User) int {
	mut v := view_of(src)
	for _ in 0 .. 2 {
		v = view_of(src)
	}
	mut f := view_of(src)
	f.s = src + '!'
	mut n := name(u)
	n += '+'
	n += name(u)
	return v.s.len + f.s.len + n.len
}

fn stored(src string, u &User) int {
	mut views := [view_of(src)]
	views << view_of(src)
	mut box := Box{
		v: view_of(src)
	}
	box.v = view_of(src)
	mut names := []string{}
	names << name(u)
	mut by_name := map[string]string{}
	by_name[name(u)] = name(u)
	return views.len + views[1].s.len + box.v.s.len + names[0].len + by_name[u.n].len
}

fn passed(src string, u &User) int {
	w := wrapped(u)
	text := '<\${name(u)}>'
	return size(view_of(src)) + name(u).len + w.len + text.len
}

fn copies(src string, u &User) int {
	n := returned_name(u)
	v := returned_view(src) or { return 0 }
	return n.len + v.s.len
}

// The callers of these functions are declared first. They own the copy that is returned.
fn returned_name(u User) string {
	n := name(u)
	return n
}

fn returned_view(s string) !View {
	return view_of(s)
}

fn main() {
	src := 'k'.repeat(6)
	u := &User{
		n: 'u'.repeat(7)
	}
	eprintln('BEGIN locals')
	a := locals(src, u)
	eprintln('END locals')
	eprintln('BEGIN changed')
	b := changed(src, u)
	eprintln('END changed')
	eprintln('BEGIN stored')
	c := stored(src, u)
	eprintln('END stored')
	eprintln('BEGIN passed')
	d := passed(src, u)
	eprintln('END passed')
	eprintln('BEGIN copies')
	e := copies(src, u)
	eprintln('END copies')
	assert e == 7 + 3
	assert a == 3 + 3 + 6 + 7 + 7 + 6
	assert b == 3 + 7 + 15
	assert c == 2 + 3 + 3 + 7 + 7
	assert d == 3 + 7 + 7 + 9
	eprintln('BEGIN mixed')
	f := fresh_mixed(u)
	eprintln('END mixed')
	assert f == 6
	assert src == 'kkkkkk'
	assert u.n == 'uuuuuuu'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_unsafe_view_returns() {
	root := os.join_path(os.vtmp_dir(), 'autofree_unsafe_view_returns_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_unsafe_view_returns_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['locals', 'changed', 'stored', 'passed', 'copies', 'mixed'] {
			r := region(out.output, name.clone())
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
