import os

// With -autofree, a function that returns `f() or { panic(err) }`, `f() or { fallback }` or
// `f()!` of a new value returns a new value too. A method called on its result frees it.
const autofree_returned_or_result_receiver_source = "module main

struct Ident {
	schema string
	entity string
}

fn (e Ident) plain() string {
	return e.schema + '.' + e.entity
}

fn new_ident(n int) !Ident {
	if n > 100 {
		return error('long')
	}
	return Ident{'s'.repeat(n), 'e'.repeat(n)}
}

fn by_panic(n int) Ident {
	return new_ident(n) or { panic(err) }
}

fn by_fallback(n int) Ident {
	return new_ident(n) or { Ident{'x'.repeat(n), 'y'.repeat(n)} }
}

fn by_propagation(n int) !Ident {
	return new_ident(n)!
}

struct Coll {
	n int
}

fn (c Coll) name() Ident {
	return new_ident(c.n) or { panic(err) }
}

fn run() ! {
	c := Coll{2}
	eprintln('BEGIN receiver')
	for _ in 0 .. 2 {
		a := by_panic(1).plain()
		b := by_fallback(1).plain()
		d := by_propagation(1)!.plain()
		e := c.name().plain()
		assert a == 's.e' && b == 's.e' && d == 's.e' && e == 'ss.ee'
	}
	eprintln('END receiver')
	s := c.name().plain()
	churn := ['q'.repeat(2), 'r'.repeat(2)]
	assert s == 'ss.ee' && churn.len == 2
}

fn main() {
	run() or { panic(err) }
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_or_result_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_or_result_receiver_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_or_result_receiver_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['receiver'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A generic function that returns its argument, a field or an element gives back the value of
// the caller. Its wrappers must not make the caller free that value.
const autofree_borrowed_generic_result_source = "module main

import os

struct Ident {
	schema string
	entity string
}

fn (e Ident) plain() string {
	return e.schema + '.' + e.entity
}

struct Box[T] {
	v T
}

fn (b Box[T]) get() !T {
	return b.v
}

fn box_or(b Box[Ident]) Ident {
	return b.get() or { panic(err) }
}

fn gen[T](x T) !T {
	return x
}

struct Holder {
	s string
}

fn (h &Holder) text() !string {
	return gen[string](h.s)!
}

fn first[T](x []T) !T {
	return x[0]
}

fn first_ident(a []Ident) !Ident {
	return first[Ident](a)!
}

fn first_opt[T](x []T) ?T {
	return x[0]
}

fn first_or(a []Ident) Ident {
	return first_opt[Ident](a) or { Ident{'x'.repeat(2), 'y'.repeat(2)} }
}

fn gen_wrap[T](x T) !T {
	return gen[T](x)!
}

fn wrapped(a Ident) !Ident {
	return gen_wrap[Ident](a)!
}

fn direct(a Ident) !Ident {
	return gen[Ident](a)
}

fn new_ident(name string, n int) Ident {
	return Ident{name.repeat(n), name.repeat(n)}
}

fn run(n int) ! {
	b := Box[Ident]{new_ident('b', n)}
	h := &Holder{'h'.repeat(n)}
	arr := [new_ident('a', n)]
	w := new_ident('w', n)
	d := new_ident('d', n)
	for _ in 0 .. 3 {
		println(box_or(b).plain())
		println(h.text()!.to_upper())
		println(first_ident(arr)!.plain())
		println(first_or(arr).plain())
		println(wrapped(w)!.plain())
		println(direct(d)!.plain())
		// A freed source string would be reused here.
		churn := ['1'.repeat(n), '2'.repeat(n), '3'.repeat(n), '4'.repeat(n)]
		assert churn.len == 4
	}
	println(b.v.plain())
	println(h.s)
	println(arr[0].plain())
	println(w.plain())
	println(d.plain())
}

fn main() {
	// The length is not known at compile time.
	run(os.args.len + 1) or { panic(err) }
}
"

fn test_autofree_borrowed_generic_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_borrowed_generic_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_borrowed_generic_result_source) or { panic(err) }
	binary := os.join_path(root, 'main.exe')
	mut expected := []string{}
	for _ in 0 .. 3 {
		expected << ['bb.bb', 'HH', 'aa.aa', 'aa.aa', 'ww.ww', 'dd.dd']
	}
	expected << ['bb.bb', 'hh', 'aa.aa', 'ww.ww', 'dd.dd']
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		build := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-o', binary, source])
		assert build.exit_code == 0, '${jobs}: ${build.output}'
		out := os.exec([binary])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space().split_into_lines() == expected, '${jobs}: ${out.output}'
	}
}
